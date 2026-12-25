(** Where the lines of a source text start. *)

type t

val of_text : string -> t

type position = { line : int; column : int }
(** Both from 1. The column counts bytes. *)

val position : t -> int -> position
(** Of an offset in the text. *)
