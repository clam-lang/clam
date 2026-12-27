(** The types of Core's values and places. Each is found from the value or the
    place alone. *)

val pointee : Core.ty -> Core.ty
(** What a pointer to a value points to. Raises for any other type. *)

val element : Core.ty -> Core.ty
(** Of an array or a slice. Raises for any other type. *)

val slice_members : Core.ty -> Core.member_decl list
(** The members of a slice of elements of the type. *)

val signature : Core.ty -> Core.signature
(** Of what a pointer to a function points to. Raises for any other type. *)

val of_root : Core.root -> Core.ty

val of_projection : Core.ty -> Core.projection -> Core.ty
(** Where the projection leads from a place of the type. *)

val of_place : Core.place -> Core.ty
val of_static : Core.static -> Core.ty
val of_operand : Core.operand -> Core.ty
val of_rvalue : Core.rvalue -> Core.ty
