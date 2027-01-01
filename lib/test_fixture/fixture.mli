(** A fixture of a test: the files of a small project in one string, with marks
    under the lines that point at parts of them, as the tests of rust-analyzer
    write them. A test writes what it expects beside the code that it is about,
    so that a reader can check it by eye, without counting columns.

    {v
    //- /shape.clmi
    type Point = struct { int x; int y; };
    //   ^^^^^ Point decl def
    //- /main.clm
    module shape = #include "shape";
    int area(shape::Point* p) { return p.x; }
    //              ^^^^^ Point
    v}

    This module reads and writes the format, and knows nothing of what a label
    means: {!Name_checks} gives the labels above their meaning.

    {1 Files}

    A line [//- /PATH] starts a file, and the lines up to the next such line are
    its text. The path is from the directory that the test makes for the files
    ({!in_directory}). A word after it says where the file is:

    {v
    the line                     the file is
    ---------------------------  -----------------------------------------
    //- /main.clm                open in the editor, and not on disk
    //- /main.clm saved          open, and on disk with the same text
    //- /shape.h closed          only on disk
    v}

    A fixture whose first line starts no file is one file, [main.clm], open and
    not on disk.

    {1 Marks}

    A line whose text is [//], spaces, and a run of [^], and then a space and a
    label, is a mark. It points at the bytes under its [^], in the closest line
    above it that is no mark. So several marks can point at one line:

    {v
    int sum(Point* p) { return p.x + p.y; }
    //  ^^^ sum def
    //                           ^ x
    v}

    A [|] in the place of the [^] points between two bytes: at the place before
    the byte under it, with an empty span. A name of a module goes to the start
    of its file, which is such a place.

    The [//] takes two columns. So a mark at the first two columns of a line is
    written with the [^] or the [|] first, and [//] after it:

    {v
    Point copy(Point p) { return p; }
    ^^^^^ // Point
    v}

    The marks are not part of the text of the file: the offsets, lines and
    columns of the text are those without them. A column is a byte, so a mark is
    under its bytes only in a line of ASCII. *)

(** Where a file of a fixture is. *)
type presence =
  | Open  (** open in the editor, and not on disk: [//- /main.clm] *)
  | Saved  (** open, and on disk with the same text: [//- /main.clm saved] *)
  | Closed  (** only on disk: [//- /shape.h closed] *)

type file = {
  path : Path.t;  (** from the directory of the fixture, as [shape.clmi] *)
  presence : presence;
  text : string;  (** without the marks *)
}

type mark = {
  path : Path.t;  (** of the file that it is in *)
  span : Source.Span.t;  (** in the text of that file, without the marks *)
  label : string;  (** what is after the [^] *)
}

type t = { files : file list; marks : mark list }
(** The files in the order of the fixture, and the marks in the order of the
    files and of the lines that they are under. *)

val parse : string -> t
(** [parse fixture] reads [fixture], in the format above. It raises
    [Invalid_argument] for a fixture that is not in it: a mark with no line
    above it, or a mark that goes past the end of its line. *)

val render : t -> string
(** [render t] is [t] in the format above, as {!parse} reads it. The marks under
    a line are in the order of their spans, and then of their labels. So
    [render (parse fixture)] is [fixture], if its marks are in that order. It
    raises [Invalid_argument] for a label that has a newline in it, and for a
    mark whose span is in no line of its file. *)

val is_open : presence -> bool
(** [is_open presence] is whether a file that is [presence] is open in the
    editor: [Open] and [Saved] are. *)

val in_directory : prefix:string -> t -> (Path.t -> 'a) -> 'a
(** [in_directory ~prefix t f] makes a new directory, whose name starts with
    [prefix], writes the files of [t] that are on disk there, and gives the
    directory to [f]. The directory is removed when [f] returns or raises. *)
