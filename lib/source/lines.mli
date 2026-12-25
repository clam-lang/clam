(** Where the lines of a source text start. *)

type t

val of_text : string -> t

type position = { line : int; column : int }
(** Both from 1. The column counts bytes. *)

val position : t -> int -> position
(** Of an offset in the text. *)

val start : t -> int -> int option
(** The offset that a line starts at, by its number from 1. *)
