(** A key for what a name stands for, which a client can keep and order: the
    same for every name of one thing, and the same in each run on the same text.
    An indexer gives it to each name of a file, as the symbol of a SCIP
    occurrence ({{:https://github.com/sourcegraph/scip}SCIP}), and writes it out
    in its own form, with the path from the root of its repository.

    {v
    // shape.clm
    int sum(Point* p) {          sum   /src/shape.clm, 4     p   local 0
        return p.x + p.y;        x     /src/shape.clmi, 26   p   local 0
    }
    v}

    A thing that other files can name is known by where it is defined: the
    canonical path of the file and the offset of the name there. That is unique,
    as one name does not define two things, also with several folders that have
    files of the same name. It is the same for each instance of a functor, which
    {!Identity} counts as one thing. It is stable as long as the text before the
    name is, which is what an index of one state of the files needs.

    A path of modules, as `shape::sum`, would last longer through edits, and
    read better. But a local, a member of a struct that has no name, and what a
    functor makes would each need a form of their own, and two such paths can be
    one thing through an alias.

    What only one file can name is numbered in that file ({!Local_numbers}). Two
    files can each have a [Local 0]. *)

type t =
  | Global of Identity.place list
      (** where it is defined: `sum` above. A module of C headers has a place in
          each header. *)
  | Local of int
      (** a number in one file: `p` above, or `elem::compare` in a functor with
          [elem : Ord] *)

val compare : t -> t -> int
