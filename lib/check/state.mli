(** What checking a module accumulates. *)

module Diagnostic = Source.Diagnostic
module Symbols = Symbol.Map

type t = {
  resolved : Resolve.t;
  values : Interface.t;
  mutable locals : Ty.t Symbols.t;  (** of every function checked so far *)
  mutable next_label : int;
  mutable diagnostics : Diagnostic.t list;  (** the last one first *)
}

val report : t -> Diagnostic.t -> unit
val new_label : t -> Typed.label
val typed : Typed.desc -> Ty.t -> Typed.expr

val invalid : Typed.expr
(** What stands for an expression that was reported. *)

val reject : t -> Ast.expr -> (Source.Span.t -> Diagnostic.t) -> Typed.expr
(** Report about an expression, and give [invalid]. A node with no token is a
    missing one, which the parser has reported. *)
