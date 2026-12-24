(** From CST nodes to views. Every CST kind is classified once, in [category],
    so a new kind is a compile error here and not a silent [None] in a cast. *)

open Ast_intf.Types
include Ast_intf.CAST

val view : Cst.Node.t -> 'k node
(** A node as a view of any kind: the caller has checked its kind. *)

type category =
  | Error_tree of error
  | Decl of decl
  | Whole_type of type_
  | Specifier of specifier
  | Suffix of suffix
  | Expr of expr
  | Stmt of stmt
  | Either of type_or_expr
  | Module_type of module_type
  | Module_expr of module_expr
  | Part  (** a piece of one of the others, found by its kind *)

val category : Cst.Node.t -> category
val of_kind : Cst.kind -> Cst.Node.t -> 'k node option

val decl_written : Cst.Node.t -> decl option
(** A declaration that is not an error tree. *)

val operand : Cst.Node.t -> operand option
val member_item : Cst.Node.t -> member_item option
