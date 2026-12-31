(** The steps that make a value from others that are already there, as Core has
    them.

    {v
    short f(short x, int y) {
        x += y;
        return x;
    }
    v}

    Here `x += y` is lowered with five of these functions, in this order:

    {v
    read      what is in x                    x
    convert   as an int                       int %2 = (int)x;
    arith     with y added                    int %3 = %2 + y;
    stored    as a short again                (short)%3
    write     into x                          x = (short)%3;
    v}

    An operand, such as `%2`, is there already. An rvalue, such as `%2 + y`, is
    one step that has not been taken: it becomes a temporary only if another
    step needs it. What gives a [Core_build.t] may need statements before its
    result. [~at] is the part of the source that a check which fails points at.
*)

val use : Core.operand -> Core.rvalue
(** [use operand] is the value of [operand], unchanged. *)

val constant_value : Core.constant -> Core.rvalue
(** [constant_value constant] is the value of [constant]. *)

val text : Ty.t -> int iarray -> Core.rvalue
(** [text t units] is a string literal of type [t] with these code units: a
    pointer to them if [t] is a pointer, as for [c"..."], and otherwise a slice
    of them. It raises for any other type. *)

val laid_out :
  State.t -> Core.operand array -> Typed.layout -> Core.rvalue Core_build.t
(** [laid_out st values layout] is the struct, union or array that [layout]
    describes. A [Value_at i] in it stands for [values.(i)], so the values can
    be in the order they were written and not that of the members:

    {v
    type Point = struct { int x; int y; };
    Point turned(int a, int b) {
        return { .y = a, .x = b };
    }

    values    [| a; b |]
    layout    Struct_of (Point, [ Value_at 1; Value_at 0 ])
    result    (Point){b, a}
    v}

    A struct inside another one is made first, in a temporary. What is in an
    anonymous member is assigned afterwards. *)

(** {1 Places} *)

val read : State.t -> Core.place -> Ty.volatility -> Core.operand Core_build.t
(** [read st place volatility] is what is in [place]. A [Stable] place is read
    where the result is used. A [Volatile] one is read here, once, into a
    temporary, as the read is an effect that must stay in order. *)

val write :
  State.t -> Core.place -> Core.rvalue -> Ty.volatility -> unit Core_build.t
(** [write st place value volatility] puts [value] in [place]. *)

val address_of :
  State.t -> Core.place -> as_:Core.ty -> Core.rvalue Core_build.t
(** [address_of st place ~as_] is a pointer to [place], of type [as_]. It is
    cast if Core gives the address another type: for `const int x`, `&x` is a
    `const int*`, but Core leaves out the `const` of a local. *)

val pointer_to :
  State.t -> Core.place -> element:Core.slot -> Core.operand Core_build.t
(** [pointer_to st place ~element] is the address of [place], as a pointer to an
    [element]. *)

(** {1 Conversions} *)

val is_not_zero : Core.operand -> Core.rvalue
(** [is_not_zero value] is a [bool]: whether [value], a number or a pointer, is
    not zero or null. *)

val truth : State.t -> Core.rvalue -> Core.rvalue Core_build.t
(** [truth st value] is [value] as a condition has it: itself if it is a [bool],
    and otherwise whether it is not zero or null. *)

val convert :
  State.t ->
  from:Ty.t ->
  into:Ty.t ->
  Core.rvalue ->
  at:Source.Span.t ->
  Core.rvalue Core_build.t
(** [convert st ~from ~into value ~at] is C's cast of [value] from the type
    [from] to [into], which can change it: `(int)2.5` is `2`, and `(bool)2` is
    `true`. From a floating type to an integer or an enum it is checked. *)

val coerce :
  State.t -> from:Ty.t -> into:Ty.t -> Core.rvalue -> Core.rvalue Core_build.t
(** [coerce st ~from ~into value] is the same [value], seen as an [into], as
    when an `int*` is passed for a `const int*`. Nothing is done if Core has one
    type for both, as for `T*` and `T*?`.

    A slice of another type is another struct in Core, so it is made again from
    the pointer and the length:

    {v
    const int[] seen(int[] xs) {
        return xs;
    }

    const int* %1 = (const int* )xs.ptr;
    const int[] %2 = (const int[]){.ptr = %1, .len = xs.len};
    return %2;
    v} *)

val stored :
  State.t ->
  Typed.place ->
  Ty.t ->
  computed_in:Ty.t ->
  Core.rvalue ->
  at:Source.Span.t ->
  Core.rvalue Core_build.t
(** [stored st target t ~computed_in result ~at] is what `+=`, `++` or `--` puts
    in [target], which holds a [t]: [result], converted from the type
    [computed_in] to [t]. If [target] is a bit-field that does not have every
    value of [t], it is checked to fit:

    {v
    type Flags = struct { unsigned char level : 3; };
    void raise(Flags* f, int by) {
        f.level += by;
    }

    int %2 = (int)f->level;
    int %3 = %2 + by;
    int %4 = #in_range(%3, 0, 7);
    f->level = (unsigned char)%4;
    v}

    The check of an integer comes first, so a sum of 256 fails, and is not the 0
    that is in its low 8 bits. A floating number is converted first, which has a
    check of its own. *)

(** {1 Arithmetic and checks} *)

val arith :
  State.t ->
  Ty.t ->
  Operator.arith ->
  Core.operand ->
  Core.operand ->
  at:Source.Span.t ->
  Core.rvalue
(** [arith st t op lhs rhs ~at] is [lhs op rhs], computed in the type [t]. On
    integers, what C leaves undefined is a failed check, such as an overflow of
    an [int]; an unsigned type wraps. It raises for an [op] that a floating [t]
    does not have. *)

val negate : State.t -> Ty.t -> Core.operand -> at:Source.Span.t -> Core.rvalue
(** [negate st t value ~at] is [-value], computed in the type [t]. For an
    integer it is [0 - value], checked as [arith] is. *)

val in_range :
  State.t ->
  Ty.t ->
  Integer.range ->
  Core.operand ->
  at:Source.Span.t ->
  Core.rvalue
(** [in_range st t range value ~at] is [value], of the integer type [t], checked
    to be in [range]. *)

val check_bound :
  State.t ->
  Core.bound_kind ->
  Ty.t ->
  Core.operand ->
  limit:Core.operand ->
  at:Source.Span.t ->
  Core.rvalue
(** [check_bound st kind t value ~limit ~at] is the position [value], of the
    integer type [t], as a [size_t], checked not to be negative or greater than
    [limit]. An [Index] must not be equal to [limit] either. *)
