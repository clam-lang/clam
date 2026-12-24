(** Line splicing, C23 translation phase 2: a backslash directly before a
    newline joins the line to the next. The lexer scans the spliced text and
    maps what it finds back to the source. *)

type t

val remove : string -> t

val text : t -> string
(** The source without its splices. *)

val span : t -> Source.Span.t -> Source.Span.t
(** A span of [text] as the span of the source it came from. *)
