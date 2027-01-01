(** C's floating types, as IEEE 754 has them, and exact arithmetic on their
    values. The compiler uses it to work out constants, such as `0.1 + 0.2`.

    OCaml's own [float] is not enough. It has only the values of a `double`, so
    it cannot hold a `long double`, and a `float` worked out with it would be
    rounded twice.

    {1 Values are rounded to a type}

    A type has a fixed number of bits for the digits of a number. Most decimal
    fractions need more, so what is kept is the nearest value that the type has:

    {v
                      nearest value, as pp_value prints it
    0.5   float       0x1p-1                    exactly 0.5
    0.1   float       0x1.99999ap-4             a little more than 0.1
    0.1   double      0x1.999999999999ap-4      closer, and also more
    v}

    These are C's hexadecimal constants: [0x1.8p+1] is 1.5 (one and eight
    sixteenths) times 2 to the power 1, so 3.

    Each operation is worked out exactly and then rounded once. In a `double`:

    {v
    0.1 + 0.2     0x1.3333333333334p-2
    0.3           0x1.3333333333333p-2      so 0.1 + 0.2 == 0.3 is false
    v} *)

(** What the target has `long double` be. *)
type extended =
  | Same_as_double  (** macOS on arm64 *)
  | Extended_80  (** the x87's, with 64 bits of precision *)
  | Quadruple  (** 128 bits, with 113 of precision *)

type t = Float | Double | Long_double of extended

val equal : t -> t -> bool

val precision : t -> int
(** [precision t] is how many bits the digits of a value of [t] have: 24 for a
    `float` and 53 for a `double`. So a `float` has every integer up to 2 to the
    power 24, and not the one after it. *)

type value
(** A number of any size and with any number of digits, an infinity or a NaN. It
    is of no type until it is rounded to one.

    [=] is whether two values are the same, unlike `==` in C. A zero has a sign,
    so `0.0` and `-0.0` are not [=]. A NaN has one too, and is [=] to one with
    the same sign. {!compare} is what C does. *)

val zero : value
(** Zero, with a positive sign. *)

val one : value

val of_float : float -> value
(** [of_float x] is exactly the value of [x], which has those of a `double`. *)

val of_literal : t -> string -> value
(** [of_literal t digits] is the value of [t] that is nearest to a constant,
    rounded once. [digits] is the constant as it is written, decimal or
    hexadecimal, but with no suffix and no `'` between its digits: ["1.5e-3"] or
    ["0x1.8p1"].

    One that is too large is infinite, as ["1e39"] is for a `float`, and one
    that is too close to zero is zero, as ["1e-46"] is. *)

val is_finite : value -> bool
(** [is_finite value] is false for an infinity and a NaN. *)

val is_negative : value -> bool
(** [is_negative value] is whether the sign of [value] is a minus, also for
    `-0.0` and a NaN. *)

val has : t -> Z.t -> bool
(** [has t integer] is whether [t] has exactly that value. A `double` has
    16777217, and a `float` does not. *)

val round : t -> value -> value
(** [round t value] is the value of [t] that is nearest to [value], as in a
    conversion to [t]. Of two that are as near, it is the one whose last bit is
    zero. It is infinite for a [value] that is too large for [t]. *)

val of_integer : t -> Z.t -> value
(** [of_integer t integer] is the value of [t] that is nearest to [integer]. For
    a `float` and 16777217 it is 16777216. *)

val wider : t -> t -> t
(** [wider a b] is the type that C converts both operands of `+` and the like
    to: the one of the two that comes later in `float`, `double`, `long double`.
*)

(** {1 Conversions to integers} *)

val truncate : Integer.t -> value -> Z.t option
(** [truncate t value] is [value] without its fraction, as `(int)value` gives
    it. It is [None] if [t] does not have that, and for a NaN:

    {v
    (int)2.9     2
    (int)-2.9    -2
    (int)3e9     None, and C leaves it undefined
    v} *)

val to_integer : Integer.t -> value -> Z.t option
(** [to_integer t value] is [value] if it is an integer that [t] has, and [None]
    otherwise: 2 for `2.0`, and [None] for `2.5`. *)

type range = { greater_than : value; less_than : value }
(** The values between the two. Neither of the two is one of them. *)

val truncatable : Integer.t -> from:t -> range
(** [truncatable t ~from] is the values of the type [from] that [truncate t] has
    a result for. The generated C checks a conversion with it.

    For an `int` and a `double`, both ends are just outside of what an `int`
    has, as `-2147483648.9` still gives an `int` when its fraction is dropped:

    {v
    greater_than                                       less_than
     -2147483649                                       2147483648
     -----o==================================================o-----
            -2147483648.9    ...    0    ...    2147483647.9
    v}

    For a `long`, a `double` does not have the integer below the smallest one,
    so [greater_than] is the next value that it has, which is 2048 less. *)

(** {1 Arithmetic} *)

(** The operators that floating types have. *)
type operator = Add | Sub | Mul | Div

val operator : Operator.arith -> operator option
(** [operator op] is [op] for floating types, or [None] for one that only
    integers have, such as `%` and `<<`. *)

val operator_text : operator -> string
(** [operator_text op] is [op] as it is written, such as ["+"]. *)

val apply : t -> operator -> value -> value -> value
(** [apply t op a b] is `a op b`, worked out exactly and rounded once to [t].

    It never fails. As in IEEE 754, `1.0 / 0.0` is infinite, and `0.0 / 0.0` is
    a NaN, as is any operation on a NaN. The sign of a NaN that it gives is not
    specified. *)

val negate : value -> value
(** [negate value] is [value] with the other sign, also for a zero and a NaN. *)

val compare : Operator.compare -> value -> value -> bool
(** [compare op a b] is `a op b` as C has it: `0.0 == -0.0` is true, and with a
    NaN only `!=` is. *)

(** {1 Text} *)

val pp : Format.formatter -> t -> unit
(** Prints a type as C writes it: [long double]. *)

val pp_value : Format.formatter -> value -> unit
(** Prints a finite value exactly, as a hexadecimal constant of C such as
    [0x1.8p+1]. The others are [infinity] and [nan], and [-infinity] and [-nan].
*)
