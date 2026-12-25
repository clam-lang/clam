(** How variables are used, told from the syntax and the names alone. *)

val without_parens : Ast.expr -> Ast.expr

val named : Resolve.t -> Ast.expr -> Symbol.t option
(** The symbol that an expression names, if it is a name alone. *)

val addressed : Resolve.t -> Cst.Node.t -> Symbol.Set.t
(** The names that `&` is applied to anywhere under a node. *)

val assigned : Resolve.t -> Cst.Node.t -> Symbol.Set.t
(** The names that are assigned to as a whole anywhere under a node. *)
