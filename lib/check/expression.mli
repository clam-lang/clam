(** Expressions. [sub] and [condition] take what the tree holds: a part that is
    missing has been reported by the parser, and gives [State.invalid]. *)

val expr : State.t -> expected:Ty.t -> Ast.expr -> Typed.expr
(** An expression where a type is required. *)

val sub : State.t -> expected:Ty.t -> Ast.expr option -> Typed.expr

val infer : State.t -> Ast.expr option -> Typed.expr
(** An expression with nothing around it that requires a type. *)

val value : State.t -> Ast.expr option -> Typed.expr
(** The same, where a `void` is an error. *)

val condition : State.t -> Ast.expr option -> Typed.expr
(** Something used as true or false. *)

val target : State.t -> Ast.expr -> (Typed.place * Ty.t) option
(** The place that an expression names, to be changed. *)

val zero_at : State.t -> Source.Span.t -> Ty.t -> Typed.expr
(** The value for zero initialization, reported at the span when the type has
    none. *)

val arithmetic : State.t -> Ast.expr -> Typed.desc -> Ty.t -> Typed.expr
(** Give an expression the type of its operands, if there is arithmetic on it.
*)

val arithmetic_operator : Ast.binary_op -> Operator.arith option
