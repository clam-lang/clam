(** The constants of Core, and the values that a module's variables start as. *)

(** {1 Constants} *)

val nothing : Core.constant
(** The only value of `void`. It is what `return;` returns, and the payload of a
    case that has none. *)

val size : int -> Core.constant
(** [size n] is [n] as a `size_t`, as for the length of an array. *)

val index : int -> Core.index
(** [index i] is the index of element [i] of an array. *)

val integer : Ty.t -> Z.t -> Core.constant
(** [integer t value] is [value] in the type [t], an integer type or an enum. *)

val floating : Ty.t -> Floating.value -> Core.constant
(** [floating t value] is [value] in the floating type [t]. *)

val zero : Core.ty -> Core.constant
(** [zero ty] is zero, or null if [ty] is a pointer. It is what a condition
    compares with. It raises for a type that is not a number or a pointer. *)

val one : Ty.t -> Core.constant
(** [one t] is 1 in the type [t], a number, for `++` and `--`. *)

val case_value : Typed.constant -> Core.constant
(** [case_value value] is what a `case` of a `switch` is compared with. It
    raises if [value] is not an integer or a `bool`. *)

(** {1 Values of variables} *)

val aligned_address : Core.slot -> Core.constant
(** [aligned_address element] is what an empty slice of [element] has as its
    pointer: a number that is an address with the alignment of [element], and
    not null. For `int[]` it is `alignof(int)`. *)

val static : State.t -> Core.ty -> Typed.constant -> Core.static
(** [static st ty value] is [value] as the value that a module's variable of
    type [ty] starts as. No statement can run before the program starts, so it
    is a single value with others inside it, and addresses are of variables:

    {v
    type Point = struct { int x; int y; };
    Point a = { 1, 2 };                 (Point){1, 2}
    int* y = &a.y;                      &a.y
    int[3] xs = { 1, 2, 3 };            (int[3]){1, 2, 3}
    int[] some = xs[1..];               (int[]){.ptr = &xs[1], .len = 2}
    int[8] zeroes = {};                 (int[8]){}
    v}

    A slice needs an array to point to. If the program gives none, the array
    becomes a variable of its own, which [State.new_array] adds to the module:

    {v
    int[] evens = { 2, 4 };

    int[2] %0 = (int[2]){2, 4};
    int[] evens = (int[]){.ptr = &%0[0], .len = 2};
    v} *)
