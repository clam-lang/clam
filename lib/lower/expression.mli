(** Expressions, which are evaluated from left to right. *)

val rvalue : State.t -> Typed.expr -> Core.rvalue Core_build.t
val operand : State.t -> Typed.expr -> Core.operand Core_build.t

val condition : State.t -> Typed.expr -> Core.operand Core_build.t
(** Its value as a `bool`. *)

val effects : State.t -> Typed.expr -> unit Core_build.t
(** An expression whose value is not used, which may have none. *)

val place : State.t -> Typed.place -> Core.place Core_build.t

val place_of : State.t -> Typed.expr -> Core.place Core_build.t
(** Where the value of an expression is, which can be a temporary. *)
