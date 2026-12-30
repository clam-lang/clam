(** The types that have led to the one that is looked at, to find one that is
    defined as itself:

    {v
    // two.clm
    type Two = same::Cell;     // same is coll::same(ints), whose Cell is a two::Two

    two::Two   ---->   coll::same(ints)::Cell   ---->   two::Two
    v} *)

type t

val none : t
(** [none] is where a type is looked up that nothing led to. *)

val add : t -> Symbol.t -> (t, Symbol.t list) result
(** [add t symbol] is [t] with [symbol] as the last type. If [symbol] is in [t]
    already, it is an [Error] with the types that led from it back to it:
    [[coll::same(ints)::Cell]] for `two::Two` above. A type that only led to the
    first [symbol] is not among them. *)
