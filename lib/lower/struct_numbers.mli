(** Counts the structs that have one name, so that the C can tell them apart.

    {v
    // shape.clmi
    type Pair = struct { int first; struct { int value; } second; };
    type Other = struct { struct { bool flag; } inner; };
    Pair pair();
    Other other();

    // shape.clm
    Pair pair() {
        type Pair = struct { long a; };
        Pair own = { 1 };
        return { (int)own.a, { 2 } };
    }
    Other other() {
        return { { true } };
    }
    v}

    {v
                                      seen by          number
    Pair, in shape.clmi               every module     1
    the type of second, no name       every module     1
    Other                             every module     1
    the type of inner, no name        every module     2
    Pair, in the function             shape only       2
    v}

    A module that includes `shape` has to come to the same numbers as `shape`,
    as both declare `pair` and `other` in C. So every struct that a module knows
    is counted, and not only those that it uses. What only `shape` knows is
    counted last.

    The structs of a module inside the file are counted by themselves. After
    `module s : Shape = other;` in `shape.clm`, the `Pair` of `s` is 1 too, and
    the others keep their numbers. The two never meet in the C: `Mono` puts the
    `Pair` of `other` in the place of that of `s`. *)

type t

val of_structs : Ty.structs -> t
(** [of_structs structs] counts the structs, unions and enum unions of each
    module in [structs], in the order of {!Symbol.Body_id.compare}. *)

val find : Symbol.Body_id.t -> t -> int
(** [find id numbers] is the number of the struct [id], from 1. It raises
    [Not_found] if [id] was not among the structs. *)
