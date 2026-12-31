(** Which open files depend on which files: an edge goes from an open file to
    each file that its last check read. A change to a file needs a new check of
    the open files that read it, and of no other.

    {v
    // shape.clmi
    type Point = struct { int x; int y; };

    // main.clm, open
    module shape = #include "shape";
    module stdio = #include "<stdio.h>";

    // notes.clm, open
    int count = 0;
    v}

    {v
    main.clm  ──> main.clm
              ──> shape.clmi
              ──> /usr/include/stdio.h, and the headers that it includes
    notes.clm ──> notes.clm
    v}

    A change to [shape.clmi] gives [main.clm], and one to [notes.clm] gives
    [notes.clm]. A check reads the interfaces that an interface includes as
    well, so the edges already go to every file that can matter, and a change
    never needs to be followed further. *)

module Uri := Linol.Lsp.Types.DocumentUri

type t

val empty : t

val record : t -> Uri.t -> Document.files_read -> t
(** [record t uri files] is [t] where the edges of [uri] go to [files], the
    files that its last check read, in place of those that it had. *)

val forget : t -> Uri.t -> t
(** [forget t uri] is [t] without [uri] and its edges, as when it is closed. *)

val readers : t -> Path.t -> Uri.t list
(** [readers t path] is each open file whose last check read the file at [path],
    a canonical path, and each one whose last check failed, as what it read is
    not known. *)
