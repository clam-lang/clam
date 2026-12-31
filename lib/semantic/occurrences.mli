(** Every name in a file, with what it stands for, what it does with it, and a
    {!Moniker} that is the same for every name of one thing. It is what an
    indexer needs of a file, as for a document of SCIP: an occurrence for each
    name, with its symbol and its role.

    {v
    // main.clm
    module shape = #include "shape";

    int area(shape::Point* p) {
        auto copy = *p;
        return shape::sum(p) + copy.x;
    }
    v}

    {v
    the name     its role   its moniker
    -----------  ---------  -------------
    shape        Uses       shape.clm:0
    area         Defines    main.clm:38
    shape        Uses       shape.clm:0
    Point        Uses       shape.clmi:5
    p            Defines    local 0
    copy         Defines    local 1
    p            Uses       local 0
    shape        Uses       shape.clm:0
    sum          Uses       shape.clm:4
    p            Uses       local 0
    copy         Uses       local 1
    x            Uses       shape.clmi:26
    v}

    The first `shape` uses the module that the file `shape.clm` defines: the
    declaration only gives it its name here.
    `lib/semantic/test/occurrences_test.ml` has a longer file, with a functor.

    A client gives each thing that is defined in the file a summary
    ({!Summary.of_referent}), from the [referent] of its name that [Defines] it.
*)

type t = {
  span : Source.Span.t;  (** the name *)
  referent : Referent.t;  (** what it stands for, as {!Name.all} finds it *)
  role : Identity.role;
  moniker : Moniker.t;
}

val in_file : Workspace.t -> Path.t -> t list
(** [in_file workspace path] is each name in the file at [path] that stands for
    something, in the order of the text, as {!Name.all} finds them. It is empty
    if the file could not be checked.

    Each name costs a search for its definition and its declaration, as
    {!Definition.of_referent} makes it, which is a few lookups. *)
