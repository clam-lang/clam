include module type of Stdlib.String

val take : int -> string -> string
(** The first [n] characters. *)

val drop : int -> string -> string
(** What follows the first [n] characters. *)

val slice : start:int -> stop:int -> string -> string
(** The characters from [start] up to [stop], which is not included. *)

module Map : Stdlib.Map.S with type key = string
module Set : Stdlib.Set.S with type elt = string
