(** The operators that are written between operands, and how tightly each binds.
    The parser builds the tree by it, and the formatter breaks the lines of a
    chain of operators by it.

    Each has a level. A higher one binds tighter:

    {v
    13  * / %            9  == !=           5  &&
    12  + -              8  &               4  ||
    11  << >>            7  ^               3  ??
    10  < > <= >=        6  |               2  ? :
                                            1  = += and so on
    v}

    So `a + b * c` is `a + (b * c)`, and in `a + b - c` both operators have one
    level. *)

type t =
  | Binary of { width : int; level : int }
      (** [width] tokens make the operator *)
  | Assignment of { width : int }
      (** `=`, `+=` and so on. It has a level only so that the parser can report
          one in an expression. *)
  | Conditional  (** the `?` of `a ? b : c` *)
  | Null_coalesce  (** `??` *)

val read : Token.kind -> joined:(int -> Token.kind -> bool) -> t option
(** [read first ~joined] is the operator that starts with the token [first], or
    [None] if none does.

    An operator that starts with `>` can be several tokens, as `>>` is two.
    [joined n kind] is whether the token [n] after [first] is a [kind], with
    nothing between it and the one before it. For `a >> 1` the result is
    [Binary { width = 2; level = 11 }], and for `a > > 1` it is
    [Binary { width = 1; level = 10 }]. *)

val level : t -> int

(** {1 The levels that the parser starts from} *)

val assignment_level : int
val conditional_level : int
val null_coalesce_level : int
