(** Text as part of a name in C. *)

val replace_invalid_chars : string -> string
(** [replace_invalid_chars text] is [text] with `_` for whatever a name cannot
    have in it: `struct point` gives `struct_point`. Two texts can give the same
    result, as `my-list` and `my.list` do. *)
