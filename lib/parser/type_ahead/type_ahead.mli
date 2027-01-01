(** What [Lookahead] found out about the types that could start at each token of
    a file, so that it scans none of them twice.

    The parser looks at what is between parentheses before it reads it, and then
    at each pair of parentheses inside:

    {v
    (x * (x * (x * x)))

    at the first `(`    the scan goes up to the last `)`
    at the second       the part from there was scanned on the way
    v}

    With every answer kept, each token is scanned once, and not once for each
    pair of parentheses around it. The parser has one table for a file
    ([Machinery.types_ahead]). *)

(** How much of a type's text could also be read as an expression. When all of
    it could, the parser may keep both readings, in a [TypeOrExpr] node, for
    name resolution to choose from.

    {v
    text              shape          as a type               as an expression
    ----------------  -------------  ----------------------  ------------------
    T*, const T       Type_only      a pointer, a const T    none
    Vec<int>, int     Type_only      a Vec of int, an int    none
    f(int)            Type_only      a function of an int    none
    T, m::T           Name_like      the type T              the variable T
    T[3]              Name_like      an array of 3 T         an element of T
    f(x)              Call_like      a function of an x      a call
    a * (b)           Operator_like  a function of a b       a product
    v} *)
type shape =
  | Type_only  (** [T*], [const T], [Vec<int>], [unsigned]: only a type *)
  | Name_like  (** a path, then [[e]] any number of times *)
  | Call_like
      (** a path with [(a, b)] somewhere after it: a function type, or a call *)
  | Operator_like
      (** The same with `a *` or `a < b >` before parentheses, or with a
          parameter `b * c`: [a * (b)], [f(b * c)], [a < b > (c)]. It can be a
          function type, or an expression with these operators. No node has both
          readings. *)

(** What a part of a type could be as an expression. *)
type reading =
  | Shape of shape
  | Awaits_operand
      (** nothing yet, as `a *` or `a < b >`: a `(b)` after it makes it one *)

type part = { stop : int; reading : reading }
(** A part of a type that ends before the token at [stop]. *)

type t
(** A table that grows while a file is parsed. *)

val create : unit -> t

val scan_once : t -> int -> (unit -> part option) -> part option
(** [scan_once t position scan] is the type that starts at [position], or [None]
    if none does. That is the result of [scan ()] the first time, and is
    remembered after that. *)
