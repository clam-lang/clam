type result = {
  tokens : Token.t list;  (** ends with [Eof] *)
  diagnostics : Source.Diagnostic.t list;
  comments : Source.Span.t list;
      (** in order; the lexer skips them, so they aren't tokens *)
}

val run : string -> result
