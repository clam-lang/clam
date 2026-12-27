(** What checking a module accumulates. *)

module Diagnostic = Source.Diagnostic
module Symbols = Symbol.Map

(** A type that a `type` in a function names. *)
type local_type = Being_defined | Defined of Ty.slot

type t = {
  target : Target.t;
  resolved : Resolve.t;
  interface : Interface.t;
  elaborate : Interface.Elaborate.t;
  mutable locals : Ty.slot Symbols.t;  (** of every function checked so far *)
  mutable local_types : local_type Symbols.t;
  mutable constants : Interface.constant Symbols.t;
      (** the enumerators declared in functions *)
  mutable next_label : int;
  flow : Flow.t;
  addressed : Symbol.Set.t;
      (** the variables whose address is taken, so that what they hold can
          change where no assignment to them is written *)
}

val create :
  Target.t ->
  Symbol.Module_id.t ->
  resolved:Resolve.t ->
  interface:Interface.t ->
  constant:Interface.Elaborate.constant ->
  addressed:Symbol.Set.t ->
  t
(** [constant] is as for [Interface.Elaborate.create]. *)

val new_label : t -> Typed.label

val structs : t -> Ty.structs
(** Those of the interface and those met in functions so far. *)

val enums : t -> Ty.enums

val incomplete : t -> Ty.t -> (Source.Span.t -> Source.Diagnostic.t) option
(** As [Interface.Elaborate.incomplete]. *)

val enumerators : t -> Ty.enum -> Ty.enumerator list

val value_type : t -> Ast.type_ -> Ty.t
(** The type of a compound literal, or of a conversion. *)

val result_type : t -> Ast.type_ -> Ty.t
(** As {!Interface.Elaborate.result}, which can be `void`. *)

val variable_types :
  t -> Ast.type_ -> Ast.variable list -> (Ast.variable * Ty.slot) list
(** As {!Interface.Elaborate.variables}. *)

val value_type_either : t -> Ast.type_or_expr -> Ty.t

val bind : t -> Token.t option -> Ty.slot -> Symbol.t option
(** Give a parameter or a variable its type, by the token that names it. [None]
    when that is missing or names nothing. *)

val define_type : t -> Symbol.t -> Ast.type_ -> unit
(** A `type` in a function. *)

val report : t -> Diagnostic.t -> unit

val report_at :
  t -> Source.Span.t option -> (Source.Span.t -> Diagnostic.t) -> unit
(** Report about a node by its span. One with no span has no token: it is
    missing, which the parser has reported. *)

val report_expr : t -> Ast.expr -> (Source.Span.t -> Diagnostic.t) -> unit
val diagnostics : t -> Diagnostic.t list

val collecting : t -> (unit -> 'a) -> 'a * Diagnostic.t list
(** As {!Interface.Elaborate.collecting}. *)

val operator_span : _ Ast.node -> Source.Span.t
(** Where the operator of an expression or an assignment that has one is. *)

val closing_brace : _ Ast.node -> Source.Span.t option
(** Of a block. [None] where it is missing. *)

val macro_span : Ast.expr_macro -> Source.Span.t

val node_span : _ Ast.node -> Source.Span.t
(** From the first token to the last. One with no token is missing, and has the
    span of what it is missing from. *)

val expr_span : Ast.expr -> Source.Span.t
(** As {!node_span}. *)

val typed : Source.Span.t -> Typed.expr_kind -> Ty.t -> Typed.expr

val invalid : Source.Span.t -> Typed.expr
(** What stands for an expression that has been reported. *)

val reject : t -> Ast.expr -> (Source.Span.t -> Diagnostic.t) -> Typed.expr
(** Report about an expression, and give {!invalid}. *)
