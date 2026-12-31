(** A key for what a name stands for, which a client can keep, order and write
    out: the same for every name of one thing, and the same in each run on the
    same text. An indexer gives it to each name of a file, as the symbol of a
    SCIP occurrence ({{:https://github.com/sourcegraph/scip}SCIP}).

    {v
    // shape.clm, in the folder of the workspace
    int sum(Point* p) {          sum   shape.clm:4    p   local 0
        return p.x + p.y;        x     shape.clmi:26  p   local 0
    }
    v}

    A thing that other files can name is known by where it is defined
    ({!Identity.Defined_at}): the path of the file from the folder of the
    workspace that holds it, and the offset of the name there. It is unique, as
    two things are not defined by one name, and the same for each instance of a
    functor, which {!Identity} counts as one thing. It is stable as long as the
    text before the name is, which is what an index of one state of the files
    needs.

    A path of modules, as `shape::sum`, would last longer through edits, and
    read better. But a local, a member of a struct that has no name, and what a
    functor makes would each need a form of their own, and two such paths can be
    one thing through an alias.

    What only one file can name is numbered in that file ({!Local_numbers}): a
    local of a function, and what only a module type defines
    ({!Identity.Declared_only}). Two files can each have a [Local 0]. *)

type place = { path : Path.t; start : Source.Offset.t }
(** The [path] of a file from the folder of the workspace that holds it
    ({!Workspace.path_in_folder}), and the offset where a name starts there. *)

type t =
  | Global of place list
      (** where it is defined, as {!Identity.Defined_at} has it: `sum` above *)
  | Local of int
      (** a number in one file: `p` above, or `elem::compare` in a functor with
          [elem : Ord] *)

val compare : t -> t -> int

val to_string : t -> string
(** [to_string t] is [t] as text, as above: `shape.clm:4` for a [Global] with
    one place, the places with a `,` between them for one with several, and
    `local 0` for a [Local]. *)
