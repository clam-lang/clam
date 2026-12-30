(** Which file of a module something is written in: the `.clmi` or the `.clm`.
    An offset alone does not say which, as each file has its own. *)

type t = Interface | Implementation
