(** Types. *)

module Struct_id = Symbol.Struct_id

type constness = Mutable | Const

(** The type of a value, which is never `const` itself. *)
type t =
  | Integer of Integer.t
  | Bool
  | Void
  | Pointer of slot  (** never null; to [Void], C's untyped pointer *)
  | Optional of t
  | Nullptr  (** the type of [nullptr] *)
  | Struct of Struct_id.t
  | Array of { element : slot; length : int }
  | Slice of slot  (** a pointer to the first element, and how many there are *)
  | Error  (** of something that has been reported; it agrees with any type *)

and slot = private { ty : t; constness : constness }
(** What a variable, a member or an element holds, and what a pointer points to:
    a type of C's with its `const`. An array and its elements are `const`
    together. *)

type signature = { params : t list; result : t }
type field = { name : string; slot : slot }

type structs = field list Struct_id.Map.t
(** The members of structs, in order. A member that a [t] has the index of is
    found here. *)

val mutable_ : t -> slot

val qualify : constness -> slot -> slot
(** Add a `const`, if that is what is given. *)

val array : slot -> int -> slot

val copied : t -> t
(** The type of a copy, whose elements can be assigned to. *)

val agrees : t -> t -> bool
val slots_agree : slot -> slot -> bool

val is_assignable : structs -> slot -> bool
(** Whether nothing in it is `const`. *)

val coerces : from:t -> into:t -> bool
(** Whether a value converts without being asked to. Not true of types that
    agree, which need no conversion. *)

val reconcile : t -> t -> t
(** What two types that should be one stand for: [Error] when they differ. *)

val reconcile_slots : slot -> slot -> slot

val holds_by_value : structs -> Struct_id.t -> t -> bool
(** Whether a value of the type has one of the struct in it. *)

val has_zero : t -> bool
(** Whether `{}` can stand for elements of the type, all zero, `false` or null.
*)

val is_error : t -> bool
(** Whether it, or what an array holds, has been reported. *)

val has_unknown_params : signature -> bool
(** Whether the type of a parameter was reported, as in `f(void)`. The number of
    parameters says nothing then. *)

val signatures_agree : signature -> signature -> bool
val pp : Format.formatter -> t -> unit
val pp_slot : Format.formatter -> slot -> unit

val pp_qualified : Format.formatter -> t -> unit
(** With the module that each struct is from. *)

val pp_signature : Format.formatter -> signature -> unit
(** As the language writes a function type: [int(int, bool)]. *)
