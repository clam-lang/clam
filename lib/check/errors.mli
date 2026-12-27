(** The checker's diagnostics. *)

module Diagnostic = Source.Diagnostic

val mismatch : Source.Span.t -> expected:Ty.t -> found:Ty.slot -> Diagnostic.t

val operands_differ :
  Source.Span.t -> operator:string -> lhs:Ty.slot -> rhs:Ty.slot -> Diagnostic.t

val no_arithmetic : Source.Span.t -> Ty.t -> Diagnostic.t
val not_comparable : Source.Span.t -> operator:string -> Ty.t -> Diagnostic.t
val functions_in_order : Source.Span.t -> operator:string -> Diagnostic.t
val not_a_condition : Source.Span.t -> Ty.t -> Diagnostic.t
val not_switchable : Source.Span.t -> Ty.t -> Diagnostic.t
val type_as_value : Source.Span.t -> Diagnostic.t

val type_in_parens : Source.Span.t -> Diagnostic.t
(** `(T)` where a value must be, as in `(T)-x`, which C reads as a cast. *)

val cast_before_postfix : Source.Span.t -> Diagnostic.t
(** `(T)(x)` in `(T)(x).y`. *)

val cast_operands : Source.Span.t -> Diagnostic.t
(** `(T)()` and `(T)(x, y)`. *)

val not_a_pointer : Source.Span.t -> Ty.t -> Diagnostic.t
val no_elements_of_void : Source.Span.t -> Diagnostic.t
val optional_pointer : Source.Span.t -> Ty.t -> Diagnostic.t
val not_optional : Source.Span.t -> operator:string -> Ty.t -> Diagnostic.t

val unused_default : Source.Span.t -> Diagnostic.t
(** Of the left side of a `??` that is never null. *)

val unused_assertion : Source.Span.t -> Diagnostic.t
(** Of the `p` of a `p!` that is never null. *)

val known_comparison : Source.Span.t -> holds:bool -> Diagnostic.t
(** Of what is compared to `nullptr` and is never null. *)

val unset : Source.Span.t -> string -> Ty.t -> Diagnostic.t
(** Of a variable that some path has given no value. *)

val no_initializer : Source.Span.t -> Diagnostic.t
val no_address : Source.Span.t -> Diagnostic.t
val no_members : Source.Span.t -> Ty.t -> Diagnostic.t
val no_member : Source.Span.t -> name:string -> Ty.t -> Diagnostic.t
val not_indexable : Source.Span.t -> Ty.t -> Diagnostic.t
val not_sliceable : Source.Span.t -> Ty.t -> Diagnostic.t
val no_elements_of_function : Source.Span.t -> Ty.t -> Diagnostic.t
val not_an_integer : Source.Span.t -> Ty.t -> Diagnostic.t
val slice_of_value : Source.Span.t -> Diagnostic.t
val part_of_slice : Source.Span.t -> Diagnostic.t
val no_slice_member : Source.Span.t -> string -> Diagnostic.t
val too_many_elements : Source.Span.t -> Ty.t -> Diagnostic.t

val too_few_elements :
  Source.Span.t ->
  Ty.t ->
  given:int ->
  length:int ->
  has_zero:bool ->
  Diagnostic.t

val no_designated_member : Source.Span.t -> Ty.t -> Diagnostic.t
(** Of a designator `.m` for what is no struct or union. *)

val no_designated_element : Source.Span.t -> Ty.t -> Diagnostic.t
(** Of a designator `[n]` for what is no array. *)

val designator_inside : Source.Span.t -> Ty.t -> Diagnostic.t
(** Of one that goes into an enum union or a slice. *)

val index_out_of_bounds : Source.Span.t -> Ty.t -> Diagnostic.t
(** Of a designator. *)

val braced_scalar : Source.Span.t -> Ty.t -> Diagnostic.t
val braced_unknown : Source.Span.t -> Diagnostic.t
val too_many_members : Source.Span.t -> Ty.t -> Diagnostic.t

type step = Member of string | Element of int

type missing =
  | Part of step list  (** by the path to it *)
  | Elements of { within : step list; first : int; last : int }
      (** and those between them *)
  | One_of of missing list  (** the members of an anonymous union *)

val missing_elements :
  Source.Span.t -> Ty.t -> missing list -> has_zero:bool -> Diagnostic.t

val missing_members :
  Source.Span.t ->
  Ty.t ->
  is_empty:bool ->
  without_zero:Ty.member option ->
  missing list ->
  Diagnostic.t
(** [without_zero] is a member that empty braces cannot give a value. *)

val no_member_given :
  Source.Span.t -> without_zero:Ty.member option -> Ty.t -> Diagnostic.t

val several_members : Source.Span.t -> Ty.t -> Diagnostic.t
val not_for_floating : Source.Span.t -> operator:string -> Ty.t -> Diagnostic.t

val constant_does_not_fit :
  Source.Span.t -> becomes:Typed.constant -> Ty.t -> Diagnostic.t

val constant_has_no_value : Source.Span.t -> Ty.t -> Diagnostic.t
(** Of one that a cast could not convert either. *)

val literal_too_large : Source.Span.t -> Ty.t -> Diagnostic.t

val not_for_c : Source.Span.t -> Ty.t -> Diagnostic.t
(** For the `...` of a C function. *)

val text : Source.Span.t -> Text.error -> Diagnostic.t

val too_large : Source.Span.t -> Diagnostic.t
(** For any integer type. *)

val conversion_arguments : Source.Span.t -> string -> Diagnostic.t
(** Of the macro of that name. *)

val no_conversion : Source.Span.t -> from:Ty.slot -> into:Ty.t -> Diagnostic.t

val casts_away_inner_null :
  Source.Span.t -> from:Ty.t -> into:Ty.t -> Diagnostic.t

val casts_away_null : Source.Span.t -> from:Ty.t -> into:Ty.t -> Diagnostic.t
val not_a_value : Source.Span.t -> Diagnostic.t
val not_a_function : Source.Span.t -> Ty.t -> Diagnostic.t
val optional_function : Source.Span.t -> Ty.t -> Diagnostic.t

val argument_count :
  Source.Span.t -> signature:Ty.signature -> found:int -> Diagnostic.t

val not_a_variable : Source.Span.t -> Diagnostic.t

val assigned_const : Source.Span.t -> Ty.slot -> Diagnostic.t
(** Of what is not [Ty.is_assignable]. *)

val return_without_value : Source.Span.t -> Ty.t -> Diagnostic.t
val return_with_value : Source.Span.t -> Diagnostic.t
val inferred_without_initializer : Source.Span.t -> Diagnostic.t
val inferred_several : Source.Span.t -> Diagnostic.t
val nothing_to_leave : Source.Span.t -> Diagnostic.t
val nothing_to_continue : Source.Span.t -> Diagnostic.t
val no_such_label : Source.Span.t -> string -> Diagnostic.t
val continue_of_switch : Source.Span.t -> string -> Diagnostic.t

val leaves_deferred : string -> Source.Span.t -> Diagnostic.t
(** For the keyword of the jump. *)

type body = If_without_else | Other_body  (** of an `else` or a loop *)

val defer_alone : body -> Source.Span.t -> Diagnostic.t
(** A warning. *)

val label_twice :
  Source.Span.t -> string -> earlier:Source.Span.t -> Diagnostic.t

val falls_through : Source.Span.t -> Diagnostic.t
val case_twice : Source.Span.t -> earlier:Source.Span.t -> Diagnostic.t
val default_twice : Source.Span.t -> earlier:Source.Span.t -> Diagnostic.t
val width_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
val index_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
val always_fails : Source.Span.t -> Constant.undefined -> Diagnostic.t
val address_of_bits : Source.Span.t -> Diagnostic.t
val address_of_unaligned : Source.Span.t -> Diagnostic.t
val length_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
val case_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option

val enumerator_not_constant :
  Source.Span.t -> Constant.error -> Diagnostic.t option

val missing_cases : Source.Span.t -> Ty.t -> string list -> Diagnostic.t
val case_not_named : Source.Span.t -> Ty.t -> Diagnostic.t
val several_cases : Source.Span.t -> Ty.t -> Diagnostic.t
val payload_of_void : Typed.member -> Source.Span.t -> Diagnostic.t
val no_case : Source.Span.t -> string -> Ty.t -> Diagnostic.t
val not_a_case_label : Source.Span.t -> Ty.t -> Diagnostic.t
val case_of_other : Source.Span.t -> Ty.t -> Diagnostic.t
val binds_nothing : Source.Span.t -> Typed.member -> Diagnostic.t
val shared_binding : Source.Span.t -> Diagnostic.t
val pointer_into_value : Source.Span.t -> Diagnostic.t
val falls_into_binding : Source.Span.t -> Diagnostic.t
val not_to_enum : Source.Span.t -> Ty.t -> Diagnostic.t
val not_from_integer : Source.Span.t -> from:Ty.t -> Diagnostic.t
val no_such_enumerator : Source.Span.t -> Ty.t -> Diagnostic.t
val end_without_return : Source.Span.t -> Ty.t -> Diagnostic.t

val not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
(** [None] when the expression has been reported. *)
