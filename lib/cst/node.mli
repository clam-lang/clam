type t = private { green : Green.t; parent : t option; index : int }
type token = private { token : Token.t; owner : t; position : int }
type element = Node of t | Token of token

val root : Green.t -> t
val kind : t -> Green.kind
val equal : t -> t -> bool
val children : t -> element list
val child_nodes : t -> t list

val find_child_node : (t -> 'a option) -> t -> 'a option
(** The first child node [f] gives a result for. *)

val tokens : t -> token list
val parent : t -> t option
val ancestors : t -> t list
val token_ancestors : token -> t list
val next_sibling : t -> element option
val prev_sibling : t -> element option
val span : t -> Source.Span.t option
val token_at_offset : t -> int -> token option
val covering : t -> Source.Span.t -> t
