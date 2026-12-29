(** Formats a file of Clam, for [clam-fmt].

    {v
    source text
      |  Lexer, Parser
      v
    tree, and comments      Trivia finds the token that each belongs to
      |  Layout
      v
    Doc                     every way to break the lines
      |  Doc.render
      v
    text                    the one that fits
    v}

    There are no options: a file has one way to be formatted. *)

exception Changed_program
(** The result would not have the tokens and comments of the source: a bug in
    the formatter, whatever the input. *)

val format : string -> (string, Source.Diagnostic.t list) result
(** [format source] is [source] formatted, in lines of at most 80 columns. A
    line is longer only if it has no place to break it, as in a long string or
    comment. The result is the errors of the lexer and the parser if there are
    any, as a broken program is not formatted. A name that is not declared or a
    wrong type is no such error. *)
