(** Numbers what only one file can name, in the order in which its names first
    stand for each, so that {!Occurrences} can give each the moniker
    [Local number]. These are:

    - a symbol that a function declares: a variable, a parameter, and a type or
      an enumerator declared in a function. A member of a struct declared in a
      function is not one: it is known by its place, as every member is.
    - what a module has from its module type, as `elem::compare` in a functor
      with [elem : Ord], which is defined only in the braces of `Ord`.
    - what is defined nowhere that a search found.

    The names in the functor of the `main.clm` of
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

    Each referent is one as {!Named.same} says, and is found in a map: a symbol
    by its id, a functor as {!Symbol.Application.compare_functors} orders it, a
    member by its body and index, a module in a {!Modules.Module_map}, and a
    module type in a {!Modules.Module_type_map}. *)

type t
(** The referents of one file that have a number so far. *)

val empty : t

val number : t -> Named.referent -> int * t
(** [number t referent] is the number of [referent] in [t], and [t] itself, if
    it has one. Else it is the next number, and [t] with [referent] numbered so.
*)
