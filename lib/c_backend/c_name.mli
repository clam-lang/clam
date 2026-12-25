(** Text as part of a name in C. *)

val part : string -> string
(** With `_` for whatever a name cannot have in it. Two texts can give the same
    part. *)
