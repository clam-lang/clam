(** Finds the children of a view. The modules of [Ast], such as [Expr_slice],
    are made of these functions.

    A part cannot be found by counting children, as one that is missing would
    shift the others. It is found by its kind, and where that is not enough, by
    the tokens around it. A slice has up to three expressions, and either of the
    last two can be left out:

    {v
    xs[1..n]     ESlice   EPath   '['   ELit 1   '..'   EPath    ']'
                          xs                            n

    xs[..n]      ESlice   EPath   '['            '..'   EPath    ']'
                          xs                            n
    v}

    The `n` is the third expression in one and the second in the other. In both
    it is what comes after the `..`. So the parts of a slice are:

    {[
    let base n = elements n |> take_until Token.LBracket |> first expr

    let low n =
      n |> after Token.LBracket |> take_until Token.DotDot |> first expr

    let high n = n |> after Token.DotDot |> first expr
    ]}

    For `xs[..n]`, [low] looks between the opening bracket and the `..`, where
    there is nothing, and gives [None].

    Counting is right where the parser puts an `ErrorTree` for a part that is
    missing, as for the sides of `a + b`. That is what [first_expr] and the two
    after it are for.

    The functions that take a [_ node] look at its children and not further
    down. *)

open Ast_intf.Types

(** {1 Children that are nodes} *)

val elements : _ node -> Cst.Node.element list
(** [elements n] is all children of [n], nodes and tokens, in order. *)

val child_views : (Cst.Node.t -> 'a option) -> _ node -> 'a list
(** [child_views cast n] is what [cast] gives for each child node of [n],
    without those for which it is [None]. [child_views expr n] is the
    expressions directly in [n]. *)

val first_child_view : (Cst.Node.t -> 'a option) -> _ node -> 'a option
(** [first_child_view cast n] is the first of [child_views cast n], and [None]
    if there is none. *)

val first : (Cst.Node.t -> 'a option) -> Cst.Node.element list -> 'a option
(** [first cast elements] is what [cast] gives for the first node in [elements]
    for which it is not [None]. It ends a search that [after] or [take_until]
    has narrowed. *)

val child : Cst.kind -> _ node -> 'k node option
(** [child kind n] is the first child node of [n] that is of [kind]. The type of
    the view comes from where the result is used, and is not checked against
    [kind]. *)

val children : Cst.kind -> _ node -> 'k node list
(** [children kind n] is every child node of [n] that is of [kind], with the
    same care for the type of the view as for [child]. *)

val within : Cst.kind -> ('k node -> 'a list) -> _ node -> 'a list
(** [within kind list n] is [list] of the first child of [n] that is of [kind],
    and empty if there is none. It is for a list that has a node of its own:
    [within Cst.ParamList (children Cst.Param)] is the parameters of a function.
*)

(** {1 Children beside a token} *)

val take_until : Token.kind -> Cst.Node.element list -> Cst.Node.element list
(** [take_until kind elements] is what comes before the first token of [kind] in
    [elements]. If there is no such token, it is all of [elements]. *)

val drop_through : Token.kind -> Cst.Node.element list -> Cst.Node.element list
(** [drop_through kind elements] is what comes after the first token of [kind]
    in [elements]. If there is no such token, it is empty. *)

val is_tok : Token.kind -> Cst.Node.element -> bool
(** [is_tok kind element] is whether [element] is a token of [kind]. *)

val after : Token.kind -> _ node -> Cst.Node.element list
(** [after kind n] is the children of [n] after its first token of [kind], and
    empty if there is no such token. *)

(** {1 Children that are tokens} *)

val child_tokens : (Token.kind -> bool) -> _ node -> Token.t list
(** [child_tokens pred n] is the tokens directly in [n] whose kind [pred]
    accepts. *)

val child_token : (Token.kind -> bool) -> _ node -> Token.t option
(** [child_token pred n] is the first of [child_tokens pred n], and [None] if
    there is none. *)

val token_as : (Token.kind -> 'a option) -> _ node -> 'a option
(** [token_as f n] is what [f] gives for the first token directly in [n] for
    which it is not [None]. It turns a keyword into a variant, as `union` into
    [Union]. *)

val is_ident : Token.kind -> bool

val ident : _ node -> Token.t option
(** [ident n] is the first name directly in [n]. For a declaration that is the
    name it declares, as the names in its type are in nodes of their own. *)

val is_qualifier : Token.kind -> bool
(** [is_qualifier kind] is whether [kind] is `const`, `volatile` or `restrict`.
*)

val is_storage_specifier : Token.kind -> bool
(** [is_storage_specifier kind] is whether [kind] is one of `static`, `extern`,
    `auto` and the other storage-class and function specifiers. *)

(** {1 Parts that several views have} *)

val attributes : _ node -> attr_spec list
(** [attributes n] is the attributes directly in [n], as the `[[a]]` of `[[a]]
    int x;`. *)

val first_expr : _ node -> expr option
(** [first_expr n] is the first of the expressions directly in [n]. An
    `ErrorTree` counts as one. *)

val second_expr : _ node -> expr option
(** [second_expr n] is the second of the expressions directly in [n]. An
    `ErrorTree` counts as one, so in `c ? : 2` it is the `ErrorTree` of the
    missing expression. *)

val third_expr : _ node -> expr option
(** [third_expr n] is the third of the expressions directly in [n]. An
    `ErrorTree` counts as one, so in `c ? : 2` it is still the `2`. *)

val type_args : _ node -> type_arg list
(** [type_args n] is the types, and the `auto`s, directly in [n], which is the
    node of what is between `<` and `>`. *)

val type_params : _ node -> type_param list
(** [type_params n] is the `A` and `B` of `type Pair<A, B>`, where [n] is the
    node of the whole declaration. *)

val case : _ node -> case option
(** [case n] is what the label [n] says: the value of `case e:`, or `default:`.
    It is [None] if [n] has neither. *)

val variadic : _ node -> Token.t option
(** [variadic n] is the `...` that ends a parameter list, where [n] is the node
    of what is between the parentheses. *)
