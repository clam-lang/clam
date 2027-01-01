(** Every name in a file, with what it stands for, what it does with it, and a
    {!Moniker} that is the same for every name of one thing. It is what an
    indexer needs of a file, as for a document of SCIP: an occurrence for each
    name, with its symbol and its role, and a relationship for each name that
    has a [defined_by].

    {v
    // main.clm
    module shape = #include "shape";

    int area(shape::Point* p) {
        auto copy = *p;
        return shape::sum(p) + copy.x;
    }
    v}

    With the paths of the places written from the folder of the files:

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

    The first `shape` uses the module that the file `shape.clm` defines, as the
    declaration is an alias, which declares nothing ({!Identity.role}).
    [lib/semantic/test/occurrences_test.ml] has a longer file, with a functor.

    What only a module type defines is known by its place in the braces, where
    the module type declares it. What a module has from its module type is
    defined there too, but is another thing for each module. So it is a local,
    with the place in the braces as its [defined_by]:

    {v
    module type Ord {
        type Key;                           Key   Defines  main.clm:61
        int compare(Key a, Key b);
    }
    module cell(elem : Ord) {
        int same(elem::Key a, elem::Key b)  Key   Uses     local 2,
                                                  defined by main.clm:61
    }
    v}

    What only the file can name is numbered from 0, in the order in which its
    names first stand for each: a local of a function, what a module has from
    its module type, and what no search finds a place for. A member of a struct
    that a function declares is no local: it is known by its place, as every
    member is. The names in the functor of the `main.clm` of
    [lib/semantic/test/occurrences_test.ml] get these numbers, after the
    parameters `a` and `b` of `int_ord::compare` above it got 0 and 1:

    {v
    module cell(elem : Ord) {
        int checks = 0;

        int same(elem::Key a, elem::Key b) {     elem::Key 2, a 3, b 4
            checks++;
            return elem::compare(a, b);          elem::compare 5, a 3, b 4
        }
    }
    v}

    A client gives each thing that is defined in the file a summary
    ({!Summary.of_referent}), from the [referent] of its name that [Defines] it.
*)

type t = {
  span : Source.Span.t;  (** the name *)
  word : string;  (** how it is spelled, as {!Name.spelled_name} has it *)
  referent : Named.referent;  (** what it stands for, as {!Name.all} finds it *)
  role : Identity.role;
  moniker : Moniker.t;
  defined_by : Moniker.t option;
      (** for a name that stands for what a module has from its module type, as
          `elem::compare` with [elem : Ord], the moniker of where it is defined:
          the `compare` in the braces of `Ord`. An indexer writes it as a
          relationship of SCIP. It is [None] for any other name. *)
}

val in_file : Workspace.t -> Path.t -> t list
(** [in_file workspace path] is each name in the file at [path] that stands for
    something, in the order of the text, as {!Name.all} finds them. It is empty
    if the file could not be checked.

    The identity and the moniker of each referent are found once, for its first
    name, with one search ({!Definition.of_referent}), and kept in a
    {!Named.Referent_map}. Each other name of it costs a lookup there, and its
    role a comparison of places ({!Identity.role}). *)
