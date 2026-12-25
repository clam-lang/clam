(** C's floating types, as IEEE 754 has them, and exact values of them. *)

(** What the target has `long double` be. *)
type extended =
  | Same_as_double
  | Extended_80  (** the x87's, with 64 bits of precision *)
  | Quadruple  (** 128 bits, with 113 of precision *)

type t = Float | Double | Long_double of extended

val equal : t -> t -> bool

val precision : t -> int
(** The bits of a significand. *)

type value
(** A number of any size, an infinity or a NaN. A zero has a sign. Two are equal
    with [=] if they are the same, unlike in C. *)

val zero : value
val one : value

val of_float : float -> value
(** The same value, which a `double` has. *)

val of_literal : t -> string -> value
(** The value nearest to a constant with no suffix and no digit separators,
    rounded once. One that is too large is infinite. *)

val is_finite : value -> bool

val has : t -> Z.t -> bool
(** Whether the type has exactly that value. *)

val round : t -> value -> value
(** The nearest value of the type, which is infinite for one that is too large.
*)

val of_integer : t -> Z.t -> value
(** The nearest value to an integer of any integer type. *)

val wider : t -> t -> t

val truncate : Integer.t -> value -> Z.t option
(** Without its fraction, if the integer type has that. *)

val to_integer : Integer.t -> value -> Z.t option
(** Its exact value, if the integer type has it. *)

type range = { above : value; below : value }

val truncatable : Integer.t -> from:t -> range
(** What [truncate] has a result for: the values of the type [from] between
    these two, and neither of them. *)

type operator = Add | Sub | Mul | Div

val operator : Operator.arith -> operator option
(** [None] for one that is only for integers. *)

val operator_text : operator -> string

val apply : t -> operator -> value -> value -> value
(** Rounded once. *)

val negate : value -> value
val compare : Operator.compare -> value -> value -> bool

val pp : Format.formatter -> t -> unit
(** As C writes it. *)

val pp_value : Format.formatter -> value -> unit
(** A finite one is in hexadecimal, as C writes it, and exact. *)
