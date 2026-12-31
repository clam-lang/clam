(** The index of a byte in the text of a file, from 0. In `int x = 1;` the
    offset of `x` is 4 and that of `;` is 9:

    {v
    i n t   x   =   1 ;
    0 1 2 3 4 5 6 7 8 9
            ^         ^
    v}

    The offset just after the last byte, here 10, is the end of the file. An
    offset is not a line or a column, and it counts bytes and not characters: in
    `"é";` the `;` is at 4. *)

type t

val of_int : int -> t
(** [of_int byte] is the offset of the byte with the index [byte]. It is for the
    places where a byte offset comes from outside an [Offset.t], such as the
    position of the lexer in its text. *)

val to_int : t -> int
(** [to_int offset] is the index of the byte at [offset], for the functions of
    the standard library that take one, such as [String.sub]. *)

val start_of_file : t
(** [start_of_file] is the offset of the first byte, 0. *)

val end_of_text : string -> t
(** [end_of_text text] is the offset just after the last byte of [text], which
    is its length. *)

val equal : t -> t -> bool
val compare : t -> t -> int
val min : t -> t -> t
val max : t -> t -> t

val add : t -> int -> t
(** [add offset bytes] is the offset [bytes] after [offset], or before it if
    [bytes] is negative. *)

val length : from:t -> until:t -> int
(** [length ~from ~until] is the number of bytes from [from] up to [until],
    which is not counted. It is negative if [until] is before [from]. *)

val pp : Format.formatter -> t -> unit
(** [pp ppf offset] prints [offset] as the number, as [4]. *)

module Map : Map.S with type key = t
