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

    There are no options: a file has one way to be formatted, or is left as it
    is if it says so with a {!Control_comment}. *)

type outcome =
  | Formatted of string
  | Turned_off  (** the file starts with `// clam-fmt: off` *)
  | Wrong_comment of Source.Diagnostic.t list
      (** a comment starts with `clam-fmt:` and does nothing *)
  | Invalid of Source.Diagnostic.t list
      (** the errors of the lexer and the parser. A name that is not declared or
          a wrong type is no such error. *)

exception Changed_program
(** The result would not have the tokens and comments of the source: a bug in
    the formatter, whatever the input. *)

val format : string -> outcome
(** [format source] is [source] formatted, in lines of at most 80 columns. A
    line is longer only if it has no place to break it, as in a long string or
    comment. A file that is [Turned_off] is not parsed, so it can have errors.
*)
