include module type of Stdlib.List

val fold : init:'acc -> ('acc -> 'a -> 'acc) -> 'a list -> 'acc
(** [fold_left] with the starting value first and the list last. *)
