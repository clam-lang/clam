(** The types of Core's expressions and places. Each is found from the
    expression alone. *)

val pointee : Core.ty -> Core.ty
(** What a pointer to a value points to. Raises for any other type. *)

val signature : Core.ty -> Core.signature
(** Of what a pointer to a function points to. Raises for any other type. *)

val of_expr : Core.expr -> Core.ty
(** Raises for a constant that is only in the value of a variable. *)

val of_place : Core.place -> Core.ty
