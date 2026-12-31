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

    The {!Options} say how long a line can be and what indents it. With the same
    options a file has one way to be formatted, or is left as it is if it says
    so with a {!Control_comment}. [clam-fmt] and the language server choose the
    options. *)

(** How long a line can be and what indents it. *)
module Options : sig
  type width = Doc.width =
    | Columns of int  (** at most this many columns *)
    | Unbounded  (** no limit: what has no newline in it stays on one line *)

  type indentation = Doc.indentation =
    | Spaces of int  (** each level is this many spaces *)
    | Tabs of int  (** each level is a tab, which counts as this many columns *)

  type t = { width : width; indentation : indentation }

  val default : t
  (** Lines of at most 80 columns, and 4 spaces for each level. *)

  val with_editorconfig : Editorconfig.t -> t -> t
  (** [with_editorconfig editorconfig fallback] is the options that
      [editorconfig] gives, and those of [fallback] where it says nothing. For
      the indentation that is:

      {v
      indent_style   indentation   its columns, the first that is set
      tab            Tabs          tab_width, fallback
      space          Spaces        indent_size, fallback
      not set        of fallback   tab_width for Tabs and indent_size for
                                   Spaces, fallback
      v}

      An [indent_size] alone sets the [tab_width] too, as {!Editorconfig} says.

      The width is [max_line_length] as [Columns], [Unbounded] for
      [max_line_length = off], and that of [fallback] if it is not set. *)

  val for_file : Path.t -> t
  (** [for_file path] is what [clam-fmt] formats the file at [path] with: the
      options of {!Editorconfig.for_file} over {!default}. It raises as that
      does. *)
end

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

val format : Options.t -> string -> outcome
(** [format options source] is [source] formatted, in lines no longer than the
    width of [options]. A line is longer only if it has no place to break it, as
    in a long string or comment. A file that is [Turned_off] is not parsed, so
    it can have errors. *)
