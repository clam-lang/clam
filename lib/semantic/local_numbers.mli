(** Numbers what only one file can name, in the order in which its names first
    stand for each, so that {!Occurrences} can give each the moniker
    [Local number]. These are what a function declares, and what is defined only
    in the braces of a module type ({!Identity.Declared_only}).

    The names in the functor of the `main.clm` of
    [lib/semantic/test/occurrences_test.ml], where the module type `Ord` above
    it has numbered 0 and 1, get:

    {v
    module cell(elem : Ord) {
        int checks = 0;
        int same(elem::Key a, elem::Key b) {     elem::Key 4, a 5, b 6
            checks++;
            return elem::compare(a, b);          elem::compare 7, a 5, b 6
        }
    }
    v}

    Each referent is one as {!Referent.same} says. A symbol, a functor and a
    member are found in a map. A module or a module type has no order, as
    {!Modules.same_module} compares some by the value itself. So one is compared
    with the others of its name that the file has numbered, which are as many as
    the modules with one module type whose module of that name the file names.
*)

type t
(** The referents of one file that have a number so far. *)

val empty : t

val number : t -> Referent.t -> int * t
(** [number t referent] is the number of [referent] in [t], and [t] itself, if
    it has one. Else it is the next number, and [t] with [referent] numbered so.
*)
