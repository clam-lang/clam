(** The types of Core's values and places. Each is found from the value or the
    place alone. *)

val unqualified : Core.ty -> Core.slot

val drop_outer_restrict : Core.ty -> Core.ty
(** The type of what is read from a place that holds this: as in C, a copy of a
    `restrict` pointer is not `restrict`. *)

val qualifiers : Core.slot -> Qualifier.qualifiers
(** As they are written after the type. *)

val pointer_to : Core.slot -> Core.ty
(** The type of the address of such a place. *)

val slice_of : Core.slot -> Core.ty
(** Of such elements. *)

val pointee : Core.ty -> Core.slot
(** What a pointer to a value points to, as it is seen through it. Raises for
    any other type. *)

val array_element : Core.ty -> Core.ty
(** Raises for what is not an array. *)

val slice_element : Core.ty -> Core.slot
(** Raises for what is not a slice. *)

val slice_members : Core.slot -> Core.member_decl list
(** The members of a slice of elements of the type. *)

val signature : Core.ty -> Core.signature
(** Of what a pointer to a function points to. Raises for any other type. *)

val of_root : Core.root -> Core.slot

val is_through_pointer : Core.projection -> bool
(** Whether it leads out of what the outer place is in. *)

val of_projection : Core.slot -> Core.projection -> Core.slot
(** Where the projection leads from such a place. As in C, a part of what is
    `const` or `volatile` is so too. *)

val of_place : Core.place -> Core.slot
val of_static : Core.static -> Core.ty
val of_operand : Core.operand -> Core.ty
val of_rvalue : Core.rvalue -> Core.ty

val is_assignable : Core.adt Symbol.Body_id.Map.t -> Core.slot -> bool
(** Whether nothing in it is `const`. *)
