include module type of Stdlib.Option

val and_then : ('a -> 'b option) -> 'a option -> 'b option
(** [bind] with the option last. *)
