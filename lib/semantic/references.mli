(** Finds the names that are the same thing as the one at an offset, as
    {!Identity.same} says: in its file, as an editor marks them when the cursor
    is on a name, or in every file of the workspace.

    {v
    // shape.clm                            the offset on `sum`
    int sum(Point* p) {                     shape.clm  4..7
        return p.x + p.y;
    }
    // main.clm
    module shape = #include "shape";
    int area(shape::Point* p) {
        return shape::sum(p);               main.clm   79..82
    }
    v}

    Only the names spelled as the one at the offset are compared
    ({!Name.spelled}), and the identity of what each stands for is found once
    for each referent. A file can only use a name if its text has the word, so
    only those files are checked, each once. *)

val in_file : Workspace.t -> Path.t -> Source.Offset.t -> Source.Span.t list
(** [in_file workspace path offset] is each name in the file at [path] that is
    spelled as the name at [offset] and is the same thing: the `a::checks` and
    `b::checks` of two instances of one functor are, and the `compare` of two
    parameters with one module type are not. They are in the order of the text,
    and the name at [offset] is one of them. It is empty if there is no name
    there, or the file could not be checked. *)

type file_references = {
  path : Path.t;  (** as {!Workspace.module_files} has it *)
  text : string;
  names : Source.Span.t list;  (** in the order of [text] *)
}
(** The names in one file that {!in_workspace} found. *)

val in_workspace :
  Workspace.t ->
  include_declaration:bool ->
  Path.t ->
  Source.Offset.t ->
  file_references list
(** [in_workspace workspace ~include_declaration path offset] is each name that
    is the same thing as the name at [offset] in the file at [path], as for
    {!in_file}, in that file first and then in each other of
    {!Workspace.module_files} whose text has the word. A file with none is left
    out. Without [include_declaration], the names that declare or define it are
    left out ({!Identity.role}).

    It is empty if there is no name at [offset], or the file could not be
    checked. *)
