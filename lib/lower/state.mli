(** What lowering a module accumulates, and what it looks up. *)

type shared
(** What all of a module has in common. *)

type t = {
  shared : shared;
  supply : Core_build.supply;
      (** for the part of the source that is being lowered *)
}

val create :
  Symbol.Module_id.t ->
  interface:Interface.t ->
  structs:Ty.structs ->
  text:string ->
  next_index:int ->
  shared
(** [text] is the source, and [next_index] the first index that no symbol of the
    module has. *)

val start : shared -> Source.Span.t -> t

val within : t -> Source.Span.t -> t
(** For a smaller part of the source. *)

val position : t -> Source.Span.t -> Core.position
val made : t -> Core.stmt_kind -> Core.stmt

(** {1 Names} *)

val bind : t -> Symbol.t -> Core.slot -> Core.local
(** The local that the symbol of a parameter or a variable stands for. *)

val global_of : Symbol.t -> Interface.value -> Core.global

val use_global : t -> Symbol.t -> Interface.value
(** What a name of the top level was declared as. It is then one of {!used}, as
    it is with each of the functions below. *)

val global : t -> Symbol.t -> Core.global
val pointer_to_function : t -> Symbol.t -> Core.constant

val global_variable : t -> Symbol.t -> Core.global * Core.slot
(** A module's variable, and what it holds. *)

val variable_place : t -> Symbol.t -> Core.place
(** Of a local or of a module's variable. *)

val used : shared -> Interface.value Symbol.Map.t
(** The names of the top level used so far. *)

val new_array : t -> Core.slot -> Core.static -> Core.global
(** A variable for an array that the program gives no name. *)

val arrays : shared -> Core.variable list
(** Those that {!new_array} has made, in order. *)

(** {1 Members} *)

val members : t -> Symbol.Body_id.t -> (int * Ty.member) list
(** As {!Ty.members}. *)

val adt_member_slot : t -> Symbol.Body_id.t -> Typed.member -> Core.slot
(** What a member holds, or the payload of a case. *)

val member_projection : t -> Core.ty -> Typed.member -> Core.projection
(** To the member of a value of the type. *)

val member_place : t -> Core.place -> Typed.member -> Core.place

val tag_of : t -> Ty.t -> Integer.t
(** The type of the tag of an enum union. *)
