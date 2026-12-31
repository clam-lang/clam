(** Choices of a random program, all from the state that it is made with. *)

val below : Random.State.t -> int -> int
(** [below random n] is a number from 0 to [n - 1]. *)

val one_of : Random.State.t -> 'a list -> 'a
(** [one_of random choices] is one of [choices], which has to have one. *)

val happens : Random.State.t -> percent:int -> bool
(** [happens random ~percent] is true in [percent] of 100 calls. *)

val shuffled : Random.State.t -> 'a list -> 'a list
(** [shuffled random items] is [items] in a random order. *)
