(** From CST nodes to views. Every CST kind is classified once, so a new kind is
    a compile error here and not a silent [None] in a cast. *)

open Ast_intf.Types
include Ast_intf.CAST

val view : Cst.Node.t -> 'k node
(** A node as a view of any kind: the caller has checked its kind. *)

val of_kind : Cst.kind -> Cst.Node.t -> 'k node option

val decl_written : Cst.Node.t -> decl option
(** A declaration that is not an error tree. *)

val operand : Cst.Node.t -> operand option
val member_item : Cst.Node.t -> member_item option
