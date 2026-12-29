(** The children of a node with what is in brackets put together, so that
    [Layout] can lay a pair of brackets out as one thing.

    The tree has the brackets of `sizeof(x)` beside the rest:

    {v
    children      sizeof   (   x   )
    pieces        sizeof   Brackets { opening = (; inner = x; closing = ) }
    v} *)

type piece =
  | Token of Token.t
  | Tree of Cst.t
  | Brackets of { opening : Token.t; inner : piece list; closing : Token.t }

(** Whether [<] and [>] are brackets in a node, as in a [TypeArgs], or
    operators, as in an [EBinary]. *)
type angles = Angle_brackets | Operators

val pieces : angles -> Cst.child list -> piece list
(** [pieces angles children] is [children] with the brackets put together. It
    raises [Invalid_argument] if one is not closed, which a file without errors
    does not have. *)

val first_token : piece -> Token.t
(** [first_token piece] is the first token in [piece], at any depth. It raises
    [Invalid_argument] if there is none, which only a tree with an error has. *)

val last_token : piece -> Token.t
(** [last_token piece] is the last token in [piece], as {!first_token}. *)
