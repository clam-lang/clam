(** Expressions. [sub] and [condition] take what the tree holds: a part that is
    missing has been reported by the parser, and gives [State.invalid]. *)

val expr : State.t -> expected:Ty.t -> Ast.expr -> Typed.expr
(** An expression where a type is required. *)

val sub : State.t -> expected:Ty.t -> Ast.expr option -> Typed.expr

val infer : State.t -> Ast.expr option -> Typed.expr
(** An expression with nothing around it that requires a type. *)

val value : State.t -> Ast.expr option -> Typed.expr
(** The same, where a `void` is an error. *)

type outcomes = { holds : Flow.facts; fails : Flow.facts }
(** What is known where a condition holds, and where it does not. *)

val condition : State.t -> Ast.expr option -> Typed.expr * outcomes
(** Something used as true or false. Control goes on from one of the outcomes,
    which is for the caller to say. *)

val simple_outcomes : State.t -> Typed.expr -> outcomes
(** Of a condition that has no conditions in it. *)

val target : State.t -> Ast.expr -> (Typed.place * Ty.t) option
(** The place that an expression names, to be assigned to. *)

val changed : State.t -> Ast.expr -> (Typed.place * Ty.t) option
(** The same, for what is read first. *)

type operands =
  | Numbers
  | Integers of { operator : string }  (** and which operator says so *)

val operands_of : Operator.arith -> operands

val arithmetic :
  State.t -> Ast.expr -> on:operands -> Typed.desc -> Ty.t -> Typed.expr
(** Give an expression the type of its operands, if there is arithmetic on it.
*)

val arithmetic_operator : Ast.binary_op -> Operator.arith option

val selection : State.t -> Ast.expr option -> Typed.expr * Ty.qualifiers option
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

val access : Typed.place -> Ty.volatility -> Typed.place
(** The place, to read or to assign to. *)

val find_member : State.t -> Ty.Body_id.t -> string -> found option
(** The member of a struct or a union, or the case of an enum union, with this
    name. *)
