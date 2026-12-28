(** The steps that make a value from others that are already there. *)

val use : Core.operand -> Core.rvalue
val constant_value : Core.constant -> Core.rvalue
val text : Ty.t -> int list -> Core.rvalue

val laid_out :
  State.t -> Core.operand array -> Typed.layout -> Core.rvalue Core_build.t
(** A value whose parts are values that are inside others. *)

(** {1 Places} *)

val read : State.t -> Core.place -> Ty.volatility -> Core.operand Core_build.t
(** A `volatile` read is an effect, which happens once and in order. *)

val write :
  State.t -> Core.place -> Core.rvalue -> Ty.volatility -> unit Core_build.t

val address_of :
  State.t -> Core.place -> as_:Core.ty -> Core.rvalue Core_build.t
(** Of the type [as_], which can have a `const` that is on a local and that Core
    leaves out. *)

val pointer_to :
  State.t -> Core.place -> element:Core.slot -> Core.operand Core_build.t

(** {1 Conversions} *)

val is_not_zero : Core.operand -> Core.rvalue

val truth : State.t -> Core.rvalue -> Core.rvalue Core_build.t
(** As a `bool`. *)

val convert :
  State.t ->
  Ty.t ->
  Ty.t ->
  Core.rvalue ->
  at:Source.Span.t ->
  Core.rvalue Core_build.t
(** C's cast from the first type to the second. *)

val coerce : State.t -> Ty.t -> Ty.t -> Core.rvalue -> Core.rvalue Core_build.t
(** From the first type to the second, where they differ in Core. *)

val stored :
  State.t ->
  Typed.place ->
  Ty.t ->
  computed_in:Ty.t ->
  Core.rvalue ->
  at:Source.Span.t ->
  Core.rvalue Core_build.t
(** A result that is stored where it was read, as the type that is there. *)

(** {1 Arithmetic and checks} *)

val arith :
  State.t ->
  Ty.t ->
  Operator.arith ->
  Core.operand ->
  Core.operand ->
  at:Source.Span.t ->
  Core.rvalue

val negate : State.t -> Ty.t -> Core.operand -> at:Source.Span.t -> Core.rvalue

val in_range :
  State.t ->
  Ty.t ->
  Integer.range ->
  Core.operand ->
  at:Source.Span.t ->
  Core.rvalue

val check :
  State.t ->
  Core.position_kind ->
  Ty.t ->
  Core.operand ->
  limit:Core.operand ->
  at:Source.Span.t ->
  Core.rvalue
(** That a position is not past the limit. *)
