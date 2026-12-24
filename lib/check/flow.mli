(** Whether control can reach the point after some statements. *)

type t = Reachable | Unreachable

val after : Typed.stmt list -> t
(** Only the shape of the statements is looked at, and whether the condition of
    a loop is a constant expression that is true. What was reported counts as
    not left, so that it is not reported again. *)
