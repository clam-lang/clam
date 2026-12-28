(** The binary operators that the AST, the typed tree and Core share.

    An assignment such as `x += y` has the [arith] of its operator, here [Add].
    `&&` and `||` are not here, as they don't always compute their right side.
*)

(** The operators that compute a number, in the order that C lists them: from
    [Add], `+`, to [Bit_or], `|`. *)
type arith =
  | Add
  | Sub
  | Mul
  | Div
  | Rem
  | Shl
  | Shr
  | Bit_and
  | Bit_xor
  | Bit_or

(** [Lt] is `<`, [Le] is `<=` and [Ne] is `!=`. Each gives a `bool`. *)
type compare = Lt | Gt | Le | Ge | Eq | Ne

val arith_text : arith -> string
(** [arith_text op] is [op] as it is written, such as ["<<"] for [Shl]. *)

val compare_text : compare -> string
(** [compare_text op] is [op] as it is written, such as ["<="] for [Le]. *)

val holds : compare -> int -> bool
(** [holds op order] is whether `a op b` is true, where [order] is what a
    function such as [Int.compare] gives for `a` and `b`: negative if `a` is
    less, zero if they are equal, and positive if `a` is greater. So
    [holds Le (Int.compare 2 3)] is true. *)
