(** The EditorConfig properties of a file, which say how it is indented and how
    long its lines may be, after {{:https://spec.editorconfig.org/}the spec}.
    `clam-fmt` and the language server format a file with them.

    An `.editorconfig` has sections, each for the files that its glob matches.
    The globs are those of the [dune-glob] library, which are not what the spec
    says: `glob.mli` shows them and where they differ. Before them, `root =
    true` says that no file in a directory above counts:

    {v
    /src/.editorconfig          /src/lib/.editorconfig
    root = true                 [*.clm]
                                indent_size = 2
    [*]
    indent_style = space
    indent_size = 4

    [*.clm]
    max_line_length = 100
    v}

    For `/src/lib/a.clm`, [for_file] reads both files, the outer one first. Each
    section that matches sets its properties, and a later one wins:

    {v
    property           from                     value
    indent_style       /src [*]                 Space
    indent_size        /src/lib [*.clm]         Some 2, in place of 4
    tab_width          indent_size              Some 2
    max_line_length    /src [*.clm]             Columns 100
    v}

    Keys, and the values of these properties, can be in any case. A line that
    starts with [#] or [;] is a comment, and one that is neither a section nor
    [key = value] is left out. The value `unset` takes away what a section
    before set. A property with a value that is not valid for it is absent, also
    if a section before gave it a valid one, and other properties are left out.
    Nothing here is an error. *)

type indent_style = Tab | Space

type max_line_length =
  | Columns of int  (** [max_line_length = 100] *)
  | Off  (** [max_line_length = off] *)

type t = {
  indent_style : indent_style option;
  indent_size : int option;
      (** the columns of one level of indentation. For [indent_size = tab], it
          is [tab_width]. [indent_style = tab] with no [indent_size] counts as
          [indent_size = tab]. *)
  tab_width : int option;
      (** the columns that a tab stands for. Without [tab_width], it is the
          [indent_size] if that is a number. *)
  max_line_length : max_line_length option;
}
(** The properties of one file. Each is [None] if no section sets it to a valid
    value. A number of columns is at least 1. *)

type file
(** An `.editorconfig` and its directory, with its globs compiled. *)

val parse : directory:Path.t -> string -> file
(** [parse ~directory text] is the `.editorconfig` in [directory] that holds
    [text]. *)

val properties : file list -> Path.t -> t
(** [properties files path] is what [files] say about the file at [path]. They
    are in the order to read them, so that a later one wins: the outermost
    first. A file whose directory does not have [path] in it says nothing.
    [path] and the directories must all be absolute, or all relative. *)

val for_file : Path.t -> t
(** [for_file path] is what the `.editorconfig` files in the directory of [path]
    and those above say about it, up to one with [root = true]. [path] need not
    be there, as for a file that is not saved yet, but its directory must. It
    raises [Sys_error] or [Unix.Unix_error] if the system refuses, as {!Fs}
    does. *)
