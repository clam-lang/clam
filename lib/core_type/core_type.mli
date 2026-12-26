(** The types of Core's expressions and places. Each is found from the
    expression alone. *)

val pointee : Core.ty -> Core.ty
(** What a pointer to a value points to. Raises for any other type. *)

val element : Core.ty -> Core.ty
(** Of an array or a slice. Raises for any other type. *)

val signature : Core.ty -> Core.signature
(** Of what a pointer to a function points to. Raises for any other type. *)

val of_expr : Core.expr -> Core.ty
val of_place : Core.place -> Core.ty
