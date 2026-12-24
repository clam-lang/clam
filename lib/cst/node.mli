(** A node of the tree with its place in it: the green node, its parent, and
    which child of the parent it is. *)

type t = private { green : Green.t; parent : t option; index : int }

type token = private { token : Token.t; owner : t; position : int }
(** A token with the node that holds it, [position] being which child it is. *)

type element = Node of t | Token of token

val root : Green.t -> t
val kind : t -> Green.kind

val equal : t -> t -> bool
(** Whether two nodes are the same node of the same tree, not merely alike. *)

val children : t -> element list
val child_nodes : t -> t list

val find_child_node : (t -> 'a option) -> t -> 'a option
(** The first child node [f] gives a result for. *)

val tokens : t -> token list
(** The tokens that are children of a node, not those further down. *)

val parent : t -> t option

val ancestors : t -> t list
(** A node, then its parent, up to the root. *)

val token_ancestors : token -> t list
val next_sibling : t -> element option
val prev_sibling : t -> element option

val span : t -> Source.Span.t option
(** From a node's first token to its last; [None] for a node with no token. *)

val token_at_offset : int -> t -> token option
(** The token of a tree that covers an offset of the source. *)

val covering : Source.Span.t -> t -> t
(** The smallest node of a tree that covers a span, or the tree itself. *)
