(** Writes what the names of a Clam project stand for as an index of
    {{:https://github.com/sourcegraph/scip}SCIP}, which code browsers and review
    tools read. [clam-scip] is the command that runs it. See
    [docs/internals/semantic.md], "An index of SCIP".

    Each module file of the workspace is a document, with an occurrence for each
    name that {!Semantic.Occurrences.in_file} finds:

    {v
    // main.clm
    module shape = #include "shape";

    int twice(shape::Point* p) { return 2 * shape::sum(p); }
    v}

    The `sum` there is an occurrence at line 2, bytes 47 to 50, with the symbol
    [clam . . . `shape.clm`/`4`.], where `shape.clm` defines `sum`.

    - A moniker {!Semantic.Moniker.Global} is the symbol
      [clam . . . `path`/`offset`.], with the path from [root], and a descriptor
      for each place if it has several. A name of a C header, whose path is
      outside [root], has its absolute path, and no document.
    - A {!Semantic.Moniker.Local} is the symbol [local n].
    - [Defines] is the role [Definition], [Declares] is [ForwardDefinition], and
      [Uses] has no role.
    - Each symbol that a document defines has its summary
      ({!Semantic.Summary.of_referent}) as its signature, in the language
      [clam]. A local with a [defined_by] has it as a relationship
      [is_definition].
    - A position is a line from 0 and a byte in it, from 0: the encoding
      [UTF8CodeUnitOffsetFromLineStart]. *)

val index : root:Path.t -> Semantic.Workspace.t -> Scip_proto.index
(** [index ~root workspace] is a document for each of
    {!Semantic.Workspace.module_files} of [workspace], with its path from
    [root], in the order of the files. A file that could not be checked has a
    document with no occurrences. *)

val encode : Scip_proto.index -> string
(** [encode index] is [index] in the binary form of protobuf, as a file of SCIP
    has it. *)
