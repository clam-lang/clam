(** Core as text, for tests and for errors in the compiler itself. *)

val pp_ty : Format.formatter -> Core.ty -> unit
val pp_constant : Format.formatter -> Core.constant -> unit
val pp_expr : Format.formatter -> Core.expr -> unit
val pp_place : Format.formatter -> Core.place -> unit
val pp_stmt : Format.formatter -> Core.stmt -> unit
val pp : Format.formatter -> Core.t -> unit
