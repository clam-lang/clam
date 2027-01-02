(** A node of the tree with its place in it: the green tree, its parent, and
    which child of the parent it is. The parents make it possible to go from a
    token back to what it is part of, as an editor does for the token under the
    cursor.

    In `int x = 1;`, from the token `1`:

    {v
    '1'  -- owner -->  ELit  -- parent -->  Variable  -->  VarDecl  -->  File
    v} *)

type t = private { green : Green.t; parent : t option; index : int }
(** [index] counts all children, tokens too. The first is 0, as is the root,
    which has no parent. *)

type token = private { token : Token.t; owner : t }
(** A token with the node that holds it. *)

type element = Node of t | Token of token

val root : Green.t -> t
(** [root tree] is the node of a whole [tree]. It has no parent. *)

val kind : t -> Green.kind

val children : t -> element list
(** [children node] is the nodes and tokens directly in [node], in order. *)

val child_nodes : t -> t list
(** [child_nodes node] is the nodes directly in [node], without the tokens. *)

val find_child_node : (t -> 'a option) -> t -> 'a option
(** [find_child_node f node] is the first result that [f] gives for a node
    directly in [node], from the first to the last. *)

val child_tokens : t -> token list
(** [child_tokens node] is the tokens directly in [node], not those further
    down. For the [Variable] of `int x = 1;` they are `x` and `=`, and the `1`
    is in the [ELit]. *)

val tokens : t -> token list
(** [tokens node] is every token in [node], at any depth, in the order of the
    source. *)

val parent : t -> t option

val ancestors : t -> t list
(** [ancestors node] is [node], then its parent, up to the root. *)

val token_ancestors : token -> t list
(** [token_ancestors token] is the node that holds [token], then its parent, up
    to the root. *)

val span : t -> Source.Span.t option
(** [span node] is from the first token in [node] to the last, at any depth. It
    is [None] for a node with no token, as the [ErrorTree] where an expression
    is missing. *)

val span_within : t -> Source.Span.t option
(** [span_within node] is the {!span} of [node], or of the nearest node around
    it that has a token. In `x = ;` the missing expression has none, and the
    assignment has. It is [None] only in a file with no token. *)

val token_at_offset : Source.Offset.t -> t -> token option
(** [token_at_offset offset node] is the token in [node], at any depth, that
    covers [offset] in the source. It is [None] between two tokens, as in a
    space or a comment. *)
