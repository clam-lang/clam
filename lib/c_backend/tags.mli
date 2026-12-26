(** What tells the structs of a module apart in C: the end of each one's tag. It
    is made from the names and the order of the structs and not from where they
    are, so that a change to anything else in an interface leaves the C of the
    modules that include it as it was. *)

type t
type keyword = Struct | Union

type tag = { keyword : keyword; name : string }
(** An enum union is a struct in C, and so is what C only declares, as it is not
    known to be a union. *)

val empty : t

val of_aggregates : Aggregates.t list -> t
(** The first struct of a name has that name, and another has its number before
    it, as in `2_Pair`. One with no name has only a number. C's `struct point`
    has the name `struct_point`. Those of an interface come first, so its module
    and every other give them the same tags. *)

val find : Symbol.Body_id.t -> t -> tag
