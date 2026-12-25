(** A `defer` that control has reached. Its statement is checked again at each
    exit from the block it is in, with what is known there, as if it were
    written there. *)

type t

val create : State.t -> (unit -> Typed.stmt list) -> t
(** The function checks the statement at the point that [Flow] is at. What is
    known now is what is known at the `defer`. *)

val run : State.t -> at:Source.Span.t option -> t list -> Typed.stmt list
(** The statements that run at an exit, the first of the list first. There are
    none where control cannot get. [at] is what leaves the block, if there is
    something to show for it. *)

val conclude : State.t -> t -> unit
(** After every exit: report what is wrong with the statement. What is wrong at
    several exits is reported once. What is wrong only because of how the block
    is left says where that is. A warning is reported only if every exit has it.
    A statement that never runs is checked where the `defer` is. *)
