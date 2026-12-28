(** Text as part of a name in C. *)

val part : string -> string
(** [part text] is [text] with `_` for whatever a name cannot have in it:
    `struct point` gives `struct_point`. Two texts can give the same part, as
    `my-list` and `my.list` do. *)
