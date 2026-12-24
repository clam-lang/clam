(** The checker's diagnostics. *)

module Diagnostic = Source.Diagnostic

val mismatch : Source.Span.t -> expected:Ty.t -> found:Ty.t -> Diagnostic.t

val operands_differ :
  Source.Span.t -> operator:string -> lhs:Ty.t -> rhs:Ty.t -> Diagnostic.t

val arithmetic_on_bool : Source.Span.t -> Diagnostic.t
val does_not_fit : Source.Span.t -> Ty.t -> Diagnostic.t
val not_a_value : Source.Span.t -> Diagnostic.t
val not_a_function : Source.Span.t -> Diagnostic.t
val not_a_name : Source.Span.t -> Diagnostic.t

val argument_count :
  Source.Span.t -> signature:Ty.signature -> found:int -> Diagnostic.t

val not_a_variable : Source.Span.t -> Diagnostic.t
val return_without_value : Source.Span.t -> Ty.t -> Diagnostic.t
val return_with_value : Source.Span.t -> Diagnostic.t
val end_without_return : Source.Span.t -> Ty.t -> Diagnostic.t

val not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
(** [None] when the expression has been reported. *)
