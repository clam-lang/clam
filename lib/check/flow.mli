(** Whether control can reach the point after some statements. *)

type t = Reachable | Unreachable

val after : Typed.stmt list -> t
(** A `return` is not left, nor is a loop whose condition is a constant
    expression that is true, nor an `if` when neither branch is. No other
    condition is looked at. What was reported counts as not left, so that it is
    not reported again. *)
