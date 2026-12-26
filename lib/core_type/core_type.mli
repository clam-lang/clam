(** The types of Core's expressions and places. Each is found from the
    expression alone. *)

val of_expr : Core.expr -> Core.ty
(** Raises for a constant that is only in the value of a variable. *)

val of_place : Core.place -> Core.ty
