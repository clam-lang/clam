(** The names that have led to the one that is looked at, to find a type or a
    module that is defined as itself:

    {v
    // two.clm
    type Two = same::Cell;     // same is coll::same(ints), whose Cell is a two::Two

    two::Two   ---->   coll::same(ints)::Cell   ---->   two::Two
    v}

    A name is a type, a function or variable, a struct, or a module that is the
    argument of a functor. Each kind is followed by itself. *)

module type Key = sig
  type t

  val compare : t -> t -> int
end

module Make (Key : Key) : sig
  type t

  val none : t
  (** [none] is where a name is looked up that nothing led to. *)

  val add : t -> Key.t -> (t, Key.t list) result
  (** [add t key] is [t] with [key] as the last name. If [key] is in [t]
      already, it is an [Error] with the names that led from it back to it:
      [[coll::same(ints)::Cell]] for `two::Two` above. A name that only led to
      the first [key] is not among them. *)
end
