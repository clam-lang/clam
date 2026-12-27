(** Writes text line by line. *)

type t

val create : unit -> t

val indented : t -> t
(** Writes to the same text, four spaces further in. *)

val line : t -> ('a, Format.formatter, unit, unit) format4 -> 'a
(** One whole line, without the newline at its end. *)

val next_line : t -> int
(** The number, from 1, of the line that is written next. *)

val text : t -> string
