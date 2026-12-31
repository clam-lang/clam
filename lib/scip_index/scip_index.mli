(** Writes what the names of a Clam project stand for as an index of
    {{:https://github.com/sourcegraph/scip}SCIP}, which code browsers and review
    tools read. [clam-scip] is the command that runs it. See
    [docs/internals/semantic.md], "An index of SCIP".

    Each module file of the workspace is a document, with an occurrence for each
    name that {!Semantic.Occurrences.in_file} finds:

    {v
    // shape.clm
    int sum(int a, int b) { return a + b; }

    // main.clm
    module shape = #include "shape";

    int twice(int a) { return shape::sum(a, a); }
    v}

    The `sum` of `main.clm` is an occurrence at line 2, bytes 33 to 36, with the
    symbol [clam . . . `shape.clm`/4.], as `shape.clm` defines `sum` at its
    offset 4.

    - A moniker {!Semantic.Moniker.Global} is the symbol
      [clam . . . `path`/offset.], with the path from [root] and each backtick
      in it doubled, and a descriptor for each place if it has several. A name
      of a C header, whose path is outside [root], has its absolute path, and no
      document.
    - A {!Semantic.Moniker.Local} is the symbol [local n].
    - [Defines] is the role [Definition], [Declares] is [ForwardDefinition], and
      [Uses] has no role.
    - Each symbol that a document defines has its summary
      ({!Semantic.Summary.of_referent}) as its signature, in the language
      [clam]. A local with a [defined_by] has it as a relationship
      [is_definition].
    - A position is a line from 0 and a byte in it, from 0: the encoding
      [UTF8CodeUnitOffsetFromLineStart]. A name that a backslash and a newline
      splice has a range of several lines.
    - A symbol has the name as it is spelled as its [display_name]. *)

type outcome = {
  index : Scip_proto.index;
  outside_root : Path.t list;
      (** the module files under [root] that are symbolic links to files outside
          it, as found by their canonical paths. They have no document, as SCIP
          has the path of each document from [root]. *)
  not_checked : (Path.t * Driver.failure) list;
      (** the files that could not be checked, with why. Each has a document
          with no occurrences. *)
}
(** An index, and what a client tells the user about the files. *)

val index : root:Path.t -> Semantic.Workspace.t -> outcome
(** [index ~root workspace] is a document for each of
    {!Semantic.Workspace.module_files} of [workspace] that is in [root], with
    its path from [root], in the order of the files. *)

val encode : Scip_proto.index -> string
(** [encode index] is [index] in the binary form of protobuf, as a file of SCIP
    has it. *)
