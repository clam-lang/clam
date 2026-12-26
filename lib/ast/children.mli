(** Finding the children of a view. Slots are found by kind, and by the tokens
    around them, so a missing piece gives [None] and does not shift its
    neighbours. *)

open Ast_intf.Types

val kids : _ node -> Cst.Node.element list

val all_kids : (Cst.Node.t -> 'a option) -> _ node -> 'a list
(** The child nodes that a cast gives a view of. *)

val first_kid : (Cst.Node.t -> 'a option) -> _ node -> 'a option

val first : (Cst.Node.t -> 'a option) -> Cst.Node.element list -> 'a option
(** The first node among some children that a cast gives a view of. *)

val child : Cst.kind -> _ node -> 'k node option
val children : Cst.kind -> _ node -> 'k node list

val within : Cst.kind -> ('k node -> 'a list) -> _ node -> 'a list
(** What the function finds in the child node of this kind, and nothing when
    there is none. *)

val take_until : Token.kind -> Cst.Node.element list -> Cst.Node.element list
(** The children before the first token of this kind. *)

val drop_through : Token.kind -> Cst.Node.element list -> Cst.Node.element list
(** The children after the first token of this kind. *)

val is_tok : Token.kind -> Cst.Node.element -> bool

val after : Token.kind -> _ node -> Cst.Node.element list
(** [drop_through] over a view's children. *)

val kid_tokens : (Token.kind -> bool) -> _ node -> Token.t list
val kid_token : (Token.kind -> bool) -> _ node -> Token.t option

val token_as : (Token.kind -> 'a option) -> _ node -> 'a option
(** What the first child token that [f] knows stands for. *)

val is_ident : Token.kind -> bool
val ident : _ node -> Token.t option
val is_qualifier : Token.kind -> bool
val is_specifier : Token.kind -> bool
val attributes : _ node -> attr_spec list
val nth_expr : int -> _ node -> expr option
val type_args : _ node -> type_arg list
val type_params : _ node -> type_param list

val case : _ node -> case option
(** [case e] or [default], in a label. *)

val variadic : _ node -> Token.t option
(** The [...] of a parameter list. *)
