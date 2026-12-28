(** The types and members of [Ty] as Core has them. *)

val ty : Ty.t -> Core.ty
(** Raises on [Error], and on a function that is not pointed to. *)

val slot : Ty.slot -> Core.slot
val signature : Ty.signature -> Core.signature

val integer_type : Ty.t -> Integer.t
(** Of an integer, or of the integers that an enum is made of. *)

val floating_type : Ty.t -> Floating.t
val member : Typed.member -> Core.member
