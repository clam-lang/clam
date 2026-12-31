(** C's integer types: which values each has, and how C converts between them.

    {v
    type              bits    from                     to
    signed char       8       -128                     127
    unsigned char     8       0                        255
    short             16      -32768                   32767
    int               32      -2147483648              2147483647
    unsigned int      32      0                        4294967295
    long              64      -9223372036854775808     9223372036854775807
    unsigned long     64      0                        18446744073709551615
    v}

    `long long` has the values of `long`, but two types are the same only if C
    says so, and those are not. The same goes for `char`, which is neither
    `signed char` nor `unsigned char`.

    Values are [Z.t], integers without a limit, so nothing here overflows. *)

type sign = Signed | Unsigned

(** The size of a type, from the smallest. [Long] and [Long_long] have the same
    number of bits, and C still puts one above the other. *)
type rank = Char | Short | Int | Long | Long_long

type t =
  | Plain_char of sign
      (** `char`, with the sign it has on the target: signed on most, and
          unsigned on Linux on arm64 *)
  | Ranked of rank * sign
      (** any other: `unsigned long` is [Ranked (Long, Unsigned)], and `signed
          char` is [Ranked (Char, Signed)] *)

val int : t

val size : t
(** C's `size_t`, which is `unsigned long` on every target there is. *)

type typed_value = { ty : t; value : Z.t }
(** An integer and the type that it has: `5L` is 5 of `long`. It is the value of
    `constexpr long LIMIT = 5;` to other modules (`Interface.Integer_constant`),
    and what the `4` of `int[4]` evaluates to (`Interface.Elaborate.evaluated`).
    A constant expression in a type is not an `Interface.constant`: it can only
    be an integer, and in [enum { A, B = A + 1 }] the `A` is an `int` and not
    yet an enumerator of its enum. `Typed.Int_value` holds the same as this. *)

val equal : t -> t -> bool

val sign : t -> sign
(** [sign t] is whether [t] has negative values. *)

val width : t -> int
(** [width t] is how many bits [t] has. *)

(** {1 Values} *)

val min : t -> Z.t
(** [min t] is the smallest value of [t]. *)

val max : t -> Z.t
(** [max t] is the largest value of [t]. *)

val fits : t -> Z.t -> bool
(** [fits t value] is whether [value] is one of the values of [t]. *)

type range = { from : Z.t; to_ : Z.t }
(** The values from [from] to [to_], with both of them. *)

val bit_field_range : t -> bits:int -> range
(** [bit_field_range t ~bits] is the values of a bit-field of type [t] with
    [bits] bits, which must be at least 1. For `unsigned int mode : 3;` it is 0
    to 7, and for an `int` of 3 bits it is -4 to 3. *)

val is_in : range -> Z.t -> bool
(** [is_in range value] is whether [value] is in [range]. *)

val has_all : t -> range -> bool
(** [has_all t range] is whether [t] has every value in [range]. *)

val pp_range : Format.formatter -> range -> unit
(** Prints a range as [0 to 7]. *)

(** {1 Conversions} *)

val unsigned : t -> t
(** [unsigned t] is the unsigned type of the same rank: `unsigned int` for an
    `int`, and `unsigned char` for a `char`. *)

val wrap : t -> Z.t -> Z.t
(** [wrap t value] is what `(t)value` gives in C: the value of [t] whose low
    bits are those of [value]. Those bits are all that is kept:

    {v
    (unsigned char)300    300 is 1 0010 1100     0010 1100 is  44
    (signed char)200      200 is   1100 1000     1100 1000 is -56
    (unsigned int)-1      all bits are 1         4294967295
    v} *)

val promoted : t -> t
(** [promoted t] is C's integer promotion of [t], which it does to each operand
    of an operator first. It is `int` for a `char` or a `short` of either sign,
    and [t] itself for any other type. *)

val common : t -> t -> t
(** [common a b] is the type that C converts both operands of `+` and the like
    to, and that the result has. [a] and [b] must have been [promoted].

    {v
    a             b                 common a b
    int           long              long                 the higher rank
    int           unsigned int      unsigned int         one rank: the unsigned
    long          unsigned int      long                 it has every value of b
    long long     unsigned long     unsigned long long   neither has all values
    v} *)

(** {1 The types of enumerators} *)

val for_enumerators : Z.t list -> t option
(** [for_enumerators values] is the type of an enum whose enumerators have
    [values], and for which no type is written. It is the first of `int`,
    `unsigned int`, `long` and `unsigned long` that has them all:

    {v
    enum { LOW = 1, HIGH = 2 }                 int
    enum { LOW = 1, HIGH = 4000000000 }        unsigned int
    enum { LOW = -1, HIGH = 4000000000 }       long
    v}

    It is [None] if none of the four does, as for -1 with the largest `unsigned
    long`. *)

val for_next_enumerator : t -> Z.t -> t
(** [for_next_enumerator t value] is the type of an enumerator with no value
    written, where the one before it has the type [t] and [value] is one more
    than its value. C23 gives each enumerator a type of its own until the end of
    the enum.

    It is [t] if that has [value], and otherwise a larger type of the same sign:

    {v
    enum {
        LAST = 2147483647,     int
        NEXT                   for_next_enumerator int 2147483648 is long
    }
    v}

    If no type of that sign is large enough, it is the one that
    [for_enumerators] gives, as in Clang. After the largest `long` comes an
    `unsigned long`. If that has no answer either, it is [t], which does not
    have the value. *)

val pp : Format.formatter -> t -> unit
(** Prints a type as C writes it: [unsigned long]. *)
