(** From nodes of the tree to views, by their kind.

    Every kind of node is classified once, so a new kind is a compile error here
    and not a silent [None] in a cast.

    [Ast] exports the casts of [Ast_intf.CAST]. The others here are for the
    modules that define the views. *)

open Ast_intf.Types
include Ast_intf.CAST

val view : Cst.Node.t -> 'k node
(** [view node] is [node] as a view of any kind. Nothing is checked: the caller
    has looked at its kind. *)

val of_kind : Cst.kind -> Cst.Node.t -> 'k node option
(** [of_kind kind node] is [node] as a view if it is of [kind], and [None] if it
    is not. The type of the view comes from where the result is used, and is not
    checked against [kind]. *)

val decl_written : Cst.Node.t -> decl option
(** [decl_written node] is [node] as a declaration, as [decl] gives it, but
    [None] for an `ErrorTree`. It is for a node that can hold both a declaration
    and an expression. In `if ()` the parser puts an `ErrorTree` where the
    condition is missing, which must not be taken for a declaration. *)

val operand : Cst.Node.t -> operand option
(** [operand node] is [node] as what can be a type or an expression, such as the
    operand of `sizeof`. An `ErrorTree` is taken for an expression. *)

val member_item : Cst.Node.t -> member_item option
(** [member_item node] is [node] as what the braces of a `struct` hold: a
    member, a `static_assert`, or an `ErrorTree`. *)
