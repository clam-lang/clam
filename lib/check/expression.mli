(** Expressions. What takes an [Ast.expr option] takes what the tree holds: a
    part that is missing has been reported by the parser, and gives
    [State.invalid]. [within] is the span of what it is missing from. *)

val expr : State.t -> expected:Ty.t -> Ast.expr -> Typed.expr
(** An expression where a type is required. *)

val sub :
  State.t ->
  within:Source.Span.t ->
  expected:Ty.t ->
  Ast.expr option ->
  Typed.expr

val infer : State.t -> within:Source.Span.t -> Ast.expr option -> Typed.expr
(** An expression with nothing around it that requires a type. *)

val infer_present : State.t -> Ast.expr -> Typed.expr

val value : State.t -> within:Source.Span.t -> Ast.expr option -> Typed.expr
(** The same, where a `void` is an error. *)

type outcomes = { holds : Flow.facts; fails : Flow.facts }
(** What is known where a condition holds, and where it does not. *)

val condition :
  State.t -> within:Source.Span.t -> Ast.expr option -> Typed.expr * outcomes
(** Something used as true or false. Control goes on from one of the outcomes,
    which is for the caller to say. *)

val simple_outcomes : State.t -> Typed.expr -> outcomes
(** Of a condition that has no conditions in it. *)

val target : State.t -> Ast.expr -> (Typed.access * Ty.t) option
(** The place that an expression names, to be assigned to. *)

val changed : State.t -> Ast.expr -> (Typed.access * Ty.t) option
(** The same, for what is read first. *)

type side = { written : Ast.expr; value : Typed.expr }
(** An operand of a binary operator. *)

type operation = {
  lhs : Typed.expr;
  rhs : Typed.expr;
  computed_in : Ty.t;  (** the type of the result *)
}

val operation :
  State.t ->
  Operator.arith ->
  side ->
  side ->
  at:Source.Span.t ->
  operation option
(** The operands as C converts them: by its usual arithmetic conversions, or
    each promoted for a shift. [None] if one is not a number, which is reported.
*)

val promote : Typed.expr -> at:Source.Span.t -> Typed.expr
(** By C's integer promotions, if it is an integer or a [bool]. *)

val require : State.t -> Ast.expr -> expected:Ty.t -> Typed.expr -> Typed.expr
(** What was found, as a value of the type required. *)

val arithmetic_operator : Ast.binary_op -> Operator.arith option

val selection :
  State.t ->
  within:Source.Span.t ->
  Ast.expr option ->
  Typed.expr * Ty.qualifiers option
(** What a `switch` is on, of any type, and whether the place it is in is
    `const`, if it is in one. *)

type found = {
  through : (Typed.member * Ty.slot) list;
      (** the anonymous members it is in, the outermost first *)
  member : Typed.member;
  slot : Ty.slot;
}

val stored : Typed.place -> Typed.expr -> at:Source.Span.t -> Typed.expr
(** A value that is assigned there, checked if it is a bit-field. *)

val find_member : State.t -> Ty.Body_id.t -> string -> found option
(** The member of a struct or a union, or the case of an enum union, with this
    name. *)
