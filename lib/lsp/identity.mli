(** What a name stands for, in a form that two names can be compared by, also
    when they are in two checks: two names are the same where their definitions
    are.

    {v
    module type Ord {
        type Key;
        int compare(Key a, Key b);     elem::compare and item::compare
    }                                  are defined here, but are not one
    module cell(elem : Ord) {
        int checks = 0;                a::checks and b::checks are defined
    }                                  here, and are one
    module a = cell(int_ord);
    module b = cell(int_ord);
    module tree(item : Ord) { ... }
    v}

    Two instances of a functor have one definition: what is written once in its
    body. But what is defined only in a module type has no code. Each module
    with the module type gives its own, so two such names are compared by what
    they are, as {!Semantic.Referent.same} does. *)

type t

type context
(** For the comparisons of one request. *)

val context : Document.t -> context
(** [context doc] is for a request about the file of [doc]. *)

val of_referent : context -> Driver.analysis -> Semantic.Referent.t -> t
(** [of_referent context analysis referent] is the places where [referent],
    which a name in the root of [analysis] stands for, is defined, as
    {!Definition.of_referent} finds them. It is [referent] itself if it is
    defined only in a module type, or has no place. *)

val same : t -> t -> bool
(** [same a b] is whether [a] and [b] are one thing: two that are defined in the
    same places, or two that are defined only in a module type and are one
    referent. Something that has no place is the same only as its own referent.
*)

val is_declaration : context -> Driver.analysis -> Semantic.Name.t -> bool
(** [is_declaration context analysis name] is whether [name], in the root of
    [analysis], is where what it stands for is declared or defined: the `sum` of
    `int sum(Point* p) { ... }`, and not that of `shape::sum(p)`. *)
