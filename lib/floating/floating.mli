(** C's floating types, as IEEE 754 has them: `float` with 32 bits and `double`
    with 64. A value of either is held as an OCaml [float]. *)

type t = Float | Double

val equal : t -> t -> bool

val of_literal : t -> string -> float
(** The value nearest to a constant with no suffix and no digit separators,
    rounded once. One that is too large is infinite. *)

val has : t -> Z.t -> bool
(** Whether the type has exactly that value. *)

val round : t -> float -> float
(** The nearest value of the type, which is infinite for one that is too large.
*)

val of_integer : t -> Z.t -> float
(** The nearest value to an integer of any integer type. *)

val wider : t -> t -> t

val truncate : Integer.t -> float -> Z.t option
(** Without its fraction, if the integer type has that. *)

val to_integer : Integer.t -> float -> Z.t option
(** Its exact value, if the integer type has it. *)

type range = { above : float; below : float }

val truncatable : Integer.t -> range
(** What [truncate] has a result for: the `double`s between these two, and
    neither of them. *)

type operator = Add | Sub | Mul | Div

val operator : Operator.arith -> operator option
(** [None] for one that is only for integers. *)

val operator_text : operator -> string
val apply : t -> operator -> float -> float -> float
val compare : Operator.compare -> float -> float -> bool

val pp : Format.formatter -> t -> unit
(** As C writes it. *)
