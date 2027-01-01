(** Text as part of a name in C. *)

val replace_invalid_chars : string -> string
(** [replace_invalid_chars text] is [text] with `_` for whatever a name cannot
    have in it: `struct point` gives `struct_point`. Two texts can give the same
    result, as `my-list` and `my.list` do. *)

val pp_digest : Format.formatter -> Digest.t -> unit
(** [pp_digest ppf digest] writes the first 8 hexadecimal digits of [digest]. *)

val pp_hash : Format.formatter -> string -> unit
(** [pp_hash ppf text] writes 8 hexadecimal digits that are made from [text], to
    keep names apart where {!replace_invalid_chars} does not: `8d777f38`. *)
