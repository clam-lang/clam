(** OCaml's [Option], with {!and_then}. *)

include module type of Stdlib.Option

val and_then : ('a -> 'b option) -> 'a option -> 'b option
(** [and_then f option] is [f x] for [Some x], and [None] for [None]. It is
    [bind] with the option last, so that it can come from a [|>]. *)
