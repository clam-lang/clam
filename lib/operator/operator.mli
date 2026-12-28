(** The binary operators that the AST, the typed tree and Core share. *)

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

type compare = Lt | Gt | Le | Ge | Eq | Ne

val arith_text : arith -> string
val compare_text : compare -> string

val holds : compare -> int -> bool
(** Of two operands in this order, as [Int.compare] gives it. *)
