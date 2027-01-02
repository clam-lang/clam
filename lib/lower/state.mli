(** What is known while a module is lowered: what the names stand for, what the
    structs have in them, and the part of the source that is being lowered. *)

type shared
(** What all of a module has in common, and what lowering it collects: the
    locals of each symbol, the names of other modules that are used, and the
    arrays that become variables. *)

type t = {
  shared : shared;
  supply : Core_build.supply;
      (** for the part of the source that is being lowered *)
}

val create :
  symbols:Symbol.Supply.t ->
  value:(Symbol.t -> Interface.value option) ->
  structs:Ty.structs ->
  is_assignable:(Ty.slot -> bool) ->
  file:Path.t ->
  lines:Source.Lines.t ->
  shared
(** [create ~symbols ~value ~structs ~is_assignable ~file ~lines] is for a
    module, or for the body of a functor in it, before anything of it is
    lowered. [value] gives the declaration of each name that it sees, and
    [structs] every struct, union and enum union that its types name.
    [is_assignable] is [Value_facts.is_assignable] for them, which can be shared
    with other modules. [file] is the `.clm` of the module and [lines] those of
    its text. [symbols] gives new symbols of the module, for the arrays that
    {!new_array} makes. *)

val start : shared -> Source.Span.t -> t
(** [start shared span] is the state for the function or variable at [span]. *)

val within : t -> Source.Span.t -> t
(** [within st span] is [st] for the smaller part [span] of the source. What is
    made with it has that part as its span. *)

val file : t -> Path.t
(** [file st] is the `.clm` of the module that is being lowered. *)

val position : t -> Source.Span.t -> Core.position
(** [position st span] is the line and column where [span] starts, for the
    message of a failed check. *)

val made : t -> Core.stmt_kind -> Core.stmt
(** [made st kind] is a statement for the part of the source that is being
    lowered. *)

(** {1 Names}

    A symbol of the checked module is a local, a function or variable of this
    module, or one from outside. In Core each of those is written in its own
    way:

    {v
    module c = #include "<errno.h>";
    int count = 2;
    int f(int n) {
        return n + count + c::errno;
    }

    n          Local              bind has given it one
    count      Native             a symbol of a Clam module
    c::errno   Header_variable    what C calls errno
    v} *)

val bind : t -> Symbol.t -> Core.slot -> Core.local
(** [bind st symbol slot] is a new local for the parameter or variable [symbol],
    which {!variable_place} finds from then on. It replaces an earlier one: a
    deferred statement is lowered once for each way out of its block, with new
    locals each time. *)

val bind_declared_const : t -> Symbol.t -> Core.slot -> Core.local
(** [bind_declared_const st symbol slot] is [bind st symbol slot], for a
    variable that the program declares `const`, as in `const int y = x;`. Its
    local is not `const` in Core, as it gets its value by an assignment, so
    {!declared_const} keeps it. *)

val declared_const : shared -> Core.local list
(** [declared_const shared] is every local that {!bind_declared_const} has made
    so far. *)

val global_of : Symbol.t -> Interface.value -> Core.global
(** [global_of symbol value] is what Core calls [symbol], declared as [value],
    which is not a local. It raises for a constant, which has no address.

    A function or variable of a module that was given a module type is always a
    [Native] one, also if the module type declares it `extern`. What it really
    is comes from the module that it is made from, and {!Mono} puts that there.
*)

val never_returns : Interface.value -> bool
(** [never_returns value] is whether [value] is a function that is `noreturn`,
    so that nothing after a call of it is reached. *)

(** Each of the next four looks up a name that is not a local, and records that
    the module uses it, for {!used}. They raise if [symbol] has no declaration.
*)

val use_global : t -> Symbol.t -> Interface.value
(** [use_global st symbol] is what [symbol] was declared as. *)

val global : t -> Symbol.t -> Core.global
(** [global st symbol] is what Core calls [symbol]. *)

val pointer_to_function : t -> Symbol.t -> Core.constant
(** [pointer_to_function st symbol] is the address of the function [symbol]. It
    raises if [symbol] is not a function. *)

val global_variable : t -> Symbol.t -> Core.global * Core.slot
(** [global_variable st symbol] is the module's variable [symbol], and what it
    holds. It raises if [symbol] is not a variable. *)

val variable_place : t -> Symbol.t -> Core.place
(** [variable_place st symbol] is the whole of the variable [symbol]: the local
    that {!bind} gave it, or else a variable outside of any function. *)

val used : shared -> Interface.value Symbol.Map.t
(** [used shared] is every name outside of a function that has been used so far,
    with its declaration. They become the imports of the module. *)

val new_array : t -> Core.slot -> Core.static -> Core.global
(** [new_array st slot value] is a new variable of the module, for an array that
    the program gives no name. It is what the slice `evens` points to in:

    {v int[] evens = { 2, 4 }; v}

    Its symbol has a number for a name, which no name in a program is. *)

val arrays : shared -> Core.variable list
(** [arrays shared] is what {!new_array} has made so far, the first one first.
*)

(** {1 Members} *)

val members : t -> Symbol.Body_id.t -> (int * Ty.member) list
(** [members st id] is the members of the struct [id] that are not padding, each
    with its place among all of them. It is [Ty.members]. *)

val is_assignable : t -> Ty.slot -> bool
(** [is_assignable st slot] is [Value_facts.is_assignable] for the structs of
    [st]: whether nothing in [slot] is `const`. *)

val adt_member_slot : t -> Symbol.Body_id.t -> Typed.member -> Core.slot
(** [adt_member_slot st id m] is what the member [m] of the struct or union [id]
    holds, or the payload if [id] is an enum union and [m] a case. *)

val member_projection : t -> Core.ty -> Typed.member -> Core.projection
(** [member_projection st outer m] is the step from a value of the type [outer]
    to its member [m]. It raises if [outer] has no members. *)

val member_place : t -> Core.place -> Typed.member -> Core.place
(** [member_place st place m] is the member [m] of what is in [place]. *)

val tag_of : t -> Ty.t -> Integer.t
(** [tag_of st t] is the type of the tag of [t], which says what case an enum
    union holds. It raises if [t] is not an enum union. *)
