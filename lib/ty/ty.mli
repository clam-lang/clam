(** Types. *)

module Body_id = Symbol.Body_id

include module type of struct
  include Qualifier
end

(** The type of a value. *)
type t =
  | Integer of Integer.t
  | Floating of Floating.t
  | Bool
  | Void
  | Pointer of pointer  (** never null; to [Void], C's untyped pointer *)
  | Optional of t
  | Nullptr  (** the type of [nullptr] *)
  | Struct of Body_id.t
  | Union of Body_id.t  (** untagged, as C's are *)
  | Enum_union of Body_id.t
  | Abstract of Symbol.t
      (** the type of that name, seen from outside the module that defines it:
          an incomplete type, equal to no other *)
  | Array of { element : t; length : int }
      (** Its elements have the access of the slot that it is in. *)
  | Slice of slice
      (** a pointer to the first element, and how many there are *)
  | Function of signature
      (** not the type of any value: what a pointer to a function points to *)
  | Enum of enum  (** the value of one of its enumerators *)
  | Error  (** of something that has been reported; it agrees with any type *)

and pointer = {
  pointee : t;
  access : access;  (** to what it points to, through it *)
  aliasing : aliasing;
}

and slice = { element : t; access : access }

and slot = private { ty : t; access : access }
(** A place: a variable, a member or an element. What it holds, and the access
    to the place itself. As in C, that to an array is that to its elements too.
*)

and signature = {
  params : t list;
  result : t;
  is_variadic : bool;  (** declared with `...`, which only a C function is *)
}

and enum = {
  id : Body_id.t;
  underlying : Integer.t;
  in_bits : Integer.t;  (** the type that a bit-field of it is laid out as *)
}

type bits = {
  width : int;  (** none only for padding: what is after it is in a new unit *)
  laid_out_as : t;
      (** the type that C is given, of numbers or `bool`. Its sign can be
          another than that of the member's type. *)
}
(** Of a bit-field. *)

type member = {
  name : string option;
  slot : slot;
  bits : bits option;
  is_unaligned : bool;  (** may be where its type must not be, in a packed one *)
}
(** One with no name is an anonymous member, which is a struct or a union, or
    padding, which is a bit-field. *)

type members = {
  members : member list;
  packing : int option;
      (** the most bytes that a member is aligned to, as C's `#pragma pack` has
          it. Only a type from a C header has one. *)
}

type body =
  | Members of members  (** of a struct *)
  | Alternatives of members  (** of a union *)
  | Cases of { tag : Integer.t; cases : member list }
      (** of an enum union. The type of one with no payload is [Void]. *)

type structs = body Body_id.Map.t
(** The bodies of structs, unions and enum unions, in order. A member that a [t]
    has the index of is found here. *)

type enumerator = { name : string; value : Z.t }

type enums = enumerator list Body_id.Map.t
(** The enumerators of enums, in order. *)

val members_of : body -> member list
(** The members of a struct or a union, or the cases of an enum union. *)

val with_members : member list -> body -> body
(** The body with these in the place of its [members_of]. *)

val all_members : structs -> Body_id.t -> member list
(** The members or the cases. Raises if the body is not known, as that of a C
    struct that is only declared. *)

val members : structs -> Body_id.t -> (int * member) list
(** Those of [all_members] that are not padding, each with its index there. *)

val has_any_alignment : t -> bool
(** Whether a value of the type can be at every address. *)

val mutable_ : t -> slot

val drop_outer_restrict : t -> t
(** The type of what is read from a place that holds this. As in C, a copy of a
    `restrict` pointer is not `restrict`. *)

val pointer_to : slot -> t
(** The type of the address of such a place. *)

val slice_of : slot -> t
(** Of such elements. *)

val pointee : pointer -> slot
(** The place, as it is seen through the pointer. *)

val element : slice -> slot

val qualify : qualifiers -> slot -> slot
(** Add these. *)

val qualifiers : slot -> qualifiers
(** As they are written after the type. *)

val inside : access -> slot -> slot
(** The place as a part of one with this access. *)

val array : slot -> int -> slot
(** Of elements that are held as this. *)

type substitution = {
  abstract : Symbol.t -> slot;  (** what to put for an abstract type *)
  body : Body_id.t -> Body_id.t;
      (** which struct, union, enum or enum union to put for one *)
}
(** What to put in the place of the abstract types and the bodies in a type. For
    one that stays as it is, the function returns the same one. *)

val substitute : substitution -> slot -> slot
(** Goes through the whole type. If [abstract] gives [int] for [Key], then
    [Key*[4]] becomes [int*[4]]. The members of a struct are not a part of its
    type, so they are not looked at. *)

val substitute_signature : substitution -> signature -> signature
(** The same for each parameter and the result. *)

val substitute_body : substitution -> body -> body
(** The same for each member. *)

val definitions : (Symbol.t -> slot) -> substitution
(** Puts what each abstract type is defined as in its place. *)

val define : (Symbol.t -> slot) -> slot -> slot
(** [substitute] with [definitions]. *)

val agrees : t -> t -> bool
val slots_agree : slot -> slot -> bool

val is_assignable : structs -> slot -> bool
(** Whether nothing in it is `const`. *)

val coerces : from:slot -> into:t -> bool
(** Whether a value converts without being asked to. Not true of types that
    agree, which need no conversion. The qualifiers of [from] are those of the
    place that an array is read from, as a slice of it points there. Of another
    value they do not matter. *)

val is_arithmetic : t -> bool
(** Whether it is a type of numbers or `bool`. A value of one converts to any
    other without being asked to, which {!coerces} does not say. *)

val promoted : t -> t
(** By C's integer promotions, if it is an integer type or `bool`. *)

val common : t -> t -> t
(** The type that arithmetic on two promoted types of numbers is in: C's usual
    arithmetic conversions. *)

val reconcile : t -> t -> t
(** What two types that should be one stand for: [Error] when they differ. *)

val reconcile_slots : slot -> slot -> slot

val holds_by_value : structs -> Body_id.t -> t -> bool
(** Whether a value of the type has one of the struct or union in it. *)

val passed_in : structs -> t -> t list
(** What the function types in a type take or return by value, however far
    behind pointers and members they are. Not looked for in the members of a C
    struct, which a header has declared. *)

val has_zero : structs -> enums -> t -> bool
(** Whether every part of a value of the type can be zero, `false` or null, so
    that empty braces can stand for it. An enum has a zero if one of its
    enumerators does. *)

val member_without_zero : structs -> enums -> Body_id.t -> member option
(** The first member that keeps a struct or a union from having a zero. It can
    be in an anonymous one. *)

val is_error : t -> bool
(** Whether it, or what an array holds, has been reported. *)

val forgets_null : from:t -> into:t -> bool
(** Whether a pointer that may be null in [from] is one that never is in [into],
    at any level of pointers, arrays and slices. The parameters and the result
    of a function are not compared. *)

val points_to_function : t -> bool
(** Whether it is a pointer to a function, which may be null. *)

val can_be_restrict : t -> bool
(** Whether it is a pointer to an object, which may be null, or an array of
    them. *)

val abstract : t -> Symbol.t option
(** The abstract type it is, if it is one. *)

val has_unknown_params : signature -> bool
(** Whether the type of a parameter was reported, as in `f(void)`. The number of
    parameters says nothing then. *)

val signatures_agree : signature -> signature -> bool
val pp : Format.formatter -> t -> unit
val pp_slot : Format.formatter -> slot -> unit

val pp_qualified : Format.formatter -> slot -> unit
(** With the module that each struct and each abstract type is from. *)

val pp_signature : Format.formatter -> signature -> unit
(** As the language writes a function type: [int(int, bool)]. *)
