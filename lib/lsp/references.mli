(** Finds every name in the workspace that is the same thing as the one at the
    cursor, as {!Identity.same} says: a highlight that goes through all files.

    {v
    // shape.clm                            the cursor on `sum`
    int sum(Point* p) {                     shape.clm  1:5
        return p.x + p.y;
    }
    // main.clm
    module shape = #include "shape";
    int area(shape::Point* p) {
        return shape::sum(p);               main.clm   3:19
    }
    v}

    A file can only use a name if its text has the word, so only those files are
    checked, each once. *)

val at :
  folders:Path.t list ->
  include_declaration:bool ->
  Document.t ->
  Linol.Lsp.Types.Position.t ->
  Linol.Lsp.Types.Location.t list
(** [at ~folders ~include_declaration doc position] is each name that is the
    same thing as the name at [position] in the file of [doc], in that file
    first and then in the others by their paths. The others are the open files,
    and each [.clm] and [.clmi] in [folders] whose text has the word. A
    directory whose name starts with `.` or `_` is left out, as `.git` and the
    `_build` of dune, which has a copy of each file. Without
    [include_declaration], the names that declare or define it are left out.

    It is empty if there is no name at [position], or the file could not be
    checked. *)
