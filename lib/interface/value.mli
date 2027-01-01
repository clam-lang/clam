(** A function, a variable or a constant of a module, with other types in it. *)

val substitute :
  Ty.substitution -> Interface_intf.Types.value -> Interface_intf.Types.value
(** [substitute substitution value] is [value] with [substitution] applied to
    its type. With `int` for `Key`, this is what `compare` becomes:

    {v int(Key a, Key b)   ->   int(int a, int b) v} *)

val c_string : Integer.t -> Ty.t
(** [c_string element] is the type of [c"..."], `const char*`, where [element]
    is the type of `char` on the target. *)

val constant_type : Interface_intf.Types.constant -> Ty.t
(** [constant_type constant] is the type of a use of [constant]: `int` after
    `constexpr int LIMIT = 64;`. *)

val ty : Interface_intf.Types.value -> Ty.t option
(** [ty value] is the type of a function or a variable, or of a macro of a C
    header that is not a constant. It is [None] for a constant. *)

val static : Interface_intf.Types.value -> C_include.static option
(** [static value] is what a use of [value] leads to that each C file has its
    own of, if [value] is from a C header and leads to such a thing. *)

val only_called : Interface_intf.Types.value -> string option
(** [only_called value] is the C type of a function of a C header that can be
    called and not be used as a value, as no type of Clam has what is in it. *)

val in_constant :
  Interface_intf.Types.value -> Interface_intf.Types.name_in_constant
(** [in_constant value] is what a name of [value] is in a constant expression:
    [Has_value] for a constant, and [Not_constant] for anything else. *)

val enumerator_being_read :
  (unit -> Integer.typed_value option) -> Interface_intf.Types.name_in_constant
(** [enumerator_being_read value] is what an enumerator whose body is being read
    is in a constant expression, where [value] is what [Elaborate.Being_read]
    gives for it: an integer, or [Reported] if its value needs itself. *)
