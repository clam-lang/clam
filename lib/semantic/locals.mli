(** The types of what is declared inside functions, which a hover shows. *)

val types : Typed.fn list -> Ty.t Symbol.Map.t
(** [types functions] is the type of each parameter and each variable in
    [functions], also of the name that a `case` gives to what it matched. It is
    the type of the value that is read from it, so without a `restrict` of the
    variable itself. *)
