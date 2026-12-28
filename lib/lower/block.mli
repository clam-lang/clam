(** The statements of a block: which of them need one, and how it is left. *)

val labeled : State.t -> Core.label -> Core.stmt list -> Core.stmt list
(** A block that can be left early, if anything in it does so. *)

val scope : Core.stmt list -> Core.stmt list
(** The statements of a function, a loop, an arm of an `if` or a block. A block
    at the end of them ends where they do, so it is not needed. *)

val block : State.t -> Core.stmt list -> Core.stmt list
(** A block, if anything is declared in it. Its only use is to say how long that
    lasts. *)

val leaving : State.t -> Core.label -> Core.stmt list -> Core.stmt list
(** Statements that end by leaving the block. *)

val or_fail :
  State.t ->
  Core.label ->
  Core.stmt_kind ->
  Core.failure ->
  at:Source.Span.t ->
  Core.stmt list
(** [or_fail st failed search failure ~at] is [search], which goes to [failed]
    where the check fails, and what fails there. *)
