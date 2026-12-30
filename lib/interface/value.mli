(** A function, a variable or a constant of a module, with other types in it. *)

val substitute :
  Ty.substitution -> Interface_intf.Types.value -> Interface_intf.Types.value
(** [substitute substitution value] is [value] with [substitution] applied to
    its type. With `int` for `Key`, this is what `compare` becomes:

    {v int(Key a, Key b)   ->   int(int a, int b) v} *)

val ty : Interface_intf.Types.value -> Ty.t option
(** [ty value] is the type of a function or a variable, or of a macro of a C
    header that is not a constant. It is [None] for a constant. *)

val static_state : Interface_intf.Types.value -> string option
(** [static_state value] is the `static` variable that a use of [value] reads or
    changes, if [value] is from a C header and there is one that can change: its
    [C_include.static_state]. *)
