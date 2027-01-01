(** Which file of a module something is written in: the `.clmi` or the `.clm`.
    An offset alone does not say which, as each file has its own. *)

type t = Interface | Implementation

val compare : t -> t -> int
(** [compare a b] puts the `.clmi` before the `.clm`. *)
