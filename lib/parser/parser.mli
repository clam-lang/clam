exception Stuck of string
(** The parser stopped making progress: a bug in the parser, whatever the input.
*)

val parse_file : Token.t list -> Cst.t * Source.Diagnostic.t list
(** Parse a [.clm] or [.clmi] file. The tree holds every token but [Eof]. *)
