(** Writes text line by line, and remembers what each line was made from. *)

type t

type line_directives = { file : Path.t; lines : Source.Lines.t }
(** The path and the lines of the module that the text is made from. *)

val create : line_directives option -> t
(** With [line_directives], a C compiler takes each line for the one of the
    module that it was made from, as `#line` says so where it has to. *)

val within : t -> Source.Span.t -> t
(** Writes to the same text, what is made from that part of the source. *)

val indented : t -> t
(** Writes to the same text, four spaces further in. *)

val line : t -> ('a, Format.formatter, unit, unit) format4 -> 'a
(** One whole line, without the newline at its end. *)

val next_line : t -> int
(** The number, from 1, of the line that is written next. *)

val text : t -> string
val source_map : t -> Source_map.t
