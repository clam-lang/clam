(** A function, a variable or a constant of a module, with other types in it. *)

val substitute :
  Ty.substitution -> Interface_intf.Types.value -> Interface_intf.Types.value
(** [substitute substitution value] is [value] with [substitution] applied to
    its type. With `int` for `Key`, this is what `compare` becomes:

    {v int(Key a, Key b)   ->   int(int a, int b) v} *)
