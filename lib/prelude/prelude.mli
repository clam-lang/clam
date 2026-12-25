(** The types that every module has without an include, such as `size_t`. Their
    names are in a scope around every module, so a declaration can shadow one.
*)

val find : string -> Symbol.t option

val types : Target.t -> (Symbol.t * Integer.t) list
(** Each is the type that the target's C headers give it. *)
