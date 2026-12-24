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
val inferred_without_initializer : Source.Span.t -> Diagnostic.t
val inferred_several : Source.Span.t -> Diagnostic.t
val nothing_to_leave : Source.Span.t -> Diagnostic.t
val nothing_to_continue : Source.Span.t -> Diagnostic.t
val no_such_label : Source.Span.t -> string -> Diagnostic.t
val continue_of_switch : Source.Span.t -> string -> Diagnostic.t

val label_twice :
  Source.Span.t -> string -> earlier:Source.Span.t -> Diagnostic.t

val misplaced_fallthrough : Source.Span.t -> Diagnostic.t
val case_twice : Source.Span.t -> earlier:Source.Span.t -> Diagnostic.t
val default_twice : Source.Span.t -> earlier:Source.Span.t -> Diagnostic.t
val case_not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
val end_without_return : Source.Span.t -> Ty.t -> Diagnostic.t

val not_constant : Source.Span.t -> Constant.error -> Diagnostic.t option
(** [None] when the expression has been reported. *)
