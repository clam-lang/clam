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
    ({!write}). A word after it says where the file is:

    {v
    the line                     the file is
    ---------------------------  -----------------------------------------
    //- /main.clm                open in the editor, and not on disk
    //- /main.clm saved          open, and on disk with the same text
    //- /shape.h closed          only on disk
    v}

    A fixture whose first line starts no file is one file, [main.clm], open and
    not on disk.

    A line [//- /PATH -> /TARGET] makes a symbolic link at [PATH] that leads to
    [TARGET], both from the directory of the files. It has no lines of its own:

    {v
    //- /link -> /real
    //- /real/shape.clmi closed
    int one();
    //- /link/main.clm
    module shape = #include "shape";
    v}

    {1 Marks}

    A line whose text is [//], spaces, and a run of [^], and then a space and a
    label, is a mark. It points at the characters under its [^], in the closest
    line above it that is no mark. So several marks can point at one line:

    {v
    int sum(Point* p) { return p.x + p.y; }
    //  ^^^ sum def
    //                           ^ x
    v}

    A [|] in the place of the [^] points between two characters: at the place
    before the character under it, with an empty span. One column past the end
    of its line, it points after the newline: at the end of the file, if the
    line is the last. A name of a module goes to the start of its file, which is
    such a place.

    The [//] takes two columns. So a mark at the first two columns of a line is
    written with the [^] or the [|] first, and [//] after it:

    {v
    Point copy(Point p) { return p; }
    ^^^^^ // Point
    v}

    The marks are not part of the text of the file: the offsets, lines and
    columns of the text are those without them.

    A column of a mark is a character of the line above it, a Unicode scalar
    value, and not a byte. So a mark lines up under the characters that it
    points at, as long as each takes one column on the screen, as [é] and [𝑥]
    do. [𝑥] is four bytes and two code units of UTF-16, which a test of
    positions needs:

    {v
    /* é𝑥 */ int sum(Point* p);
    //           ^^^ sum decl
    v}

    A wide character, as [😀] or [日], takes two columns on most screens, and one
    here. A line with marks under it is easier to read without them. *)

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

type link = {
  path : Path.t;  (** of the link, from the directory of the fixture *)
  target : Path.t;  (** where it leads, from the same directory *)
}

type mark = {
  path : Path.t;  (** of the file that it is in *)
  span : Source.Span.t;  (** in the text of that file, without the marks *)
  label : string;  (** what is after the [^] *)
}

type t = { files : file list; links : link list; marks : mark list }
(** The files and the links in the order of the fixture, and the marks in the
    order of the files and of the lines that they are under. *)

val parse : string -> t
(** [parse fixture] reads [fixture], in the format above. It raises
    [Invalid_argument] for a fixture that is not in it: a mark with no line
    above it, a mark that goes past the end of its line, or a link with lines
    after it. *)

val render : t -> string
(** [render t] is [t] in the format above, as {!parse} reads it. The links come
    first, and the marks under a line are in the order of their spans, and then
    of their labels. So [render (parse fixture)] is [fixture], if its links and
    its marks are in that order. It raises [Invalid_argument] for a label that
    has a newline in it, and for a mark whose span is in no line of its file. *)

val is_open : presence -> bool
(** [is_open presence] is whether a file that is [presence] is open in the
    editor: [Open] and [Saved] are. *)

val write : t -> Path.t -> unit
(** [write t directory] writes the files of [t] that are on disk, [Saved] and
    [Closed], in [directory], with the directories that their paths have, and
    makes its links there. *)
