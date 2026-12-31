(** Where the lines of a source text start, to go from an offset to a line and a
    column and back.

    For the text `int x;`, `int y;`, each on its own line, the starts are:

    {v
    line 1   offsets 0 to 6     int x;   and its newline
    line 2   offsets 7 to 13    int y;   and its newline
    line 3   offset 14          empty, as the text ends in a newline
    v}

    So the offset 11, which is the second `y`, is at line 2, column 5. *)

type t

val of_text : string -> t
(** [of_text text] finds the lines of [text]. It reads the whole text, so make
    one for a file and use it for every offset. *)

type position = { line : int; column : int }
(** A place as it is shown to people. Both numbers start at 1, and the column
    counts bytes, not characters. *)

val position : t -> Offset.t -> position
(** [position lines offset] is the line and column of [offset]. A newline is in
    the line that it ends. *)

val start : t -> int -> Offset.t option
(** [start lines line] is the offset of the first byte of the line with the
    number [line], counted from 1. It is [None] if the text has no such line. *)
