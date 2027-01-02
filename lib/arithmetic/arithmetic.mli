(** What the operators of Clam do to numbers, with what C23 leaves undefined as
    an error. Two evaluators share it: `Check`'s [Constant], which evaluates the
    typed tree of a constant expression, and [Core_eval], which runs a
    `constexpr` function. So `2147483647 + 1` fails in the same way in both:

    {v
    int big = 2147483647 + 1;          Constant: Undefined Overflow

    constexpr int next(int n) { return n + 1; }
    int bigger = next(2147483647);     Core_eval: Overflow in the addition
    v}

    The numbers are of any size ([Z.t]), so an operation is first done exactly,
    and then the result is looked at: does the type have it? *)

(** Why an operation has no value: what C23 leaves undefined for the operators
    on integers, and what else Clam checks. When the program runs, each of these
    is a check that stops it, but for floating types, whose operators always
    have a value then ({!floating_rule}). *)
type undefined =
  | Overflow  (** `2147483647 + 1` *)
  | Division_by_zero  (** `1 / 0` and `1 % 0`, and `1.0 / 0.0` in a constant *)
  | Not_a_number
      (** `1e300 * 1e300 * 0.0` in a constant: the result is a NaN *)
  | Shift_count
      (** `1 << 32`: negative, or not less than the width of the type *)
  | Shift_of_negative  (** `-1 << 2`, to the left only *)
  | Does_not_fit
      (** `(int)(1e30)`: a floating number with no value in the integer type it
          is converted to *)
  | No_enumerator
      (** `#to_enum(Color, 7)`, where no enumerator of `Color` is 7 *)
  | Out_of_bounds  (** `table[4]` of an `int[4]` *)
  | Outside of Integer.range
      (** 9 for a bit-field `unsigned mode : 3`, which has these values *)
  | Null_pointer  (** `p!`, where `p` is null *)

val integer :
  Integer.t -> Operator.arith -> Z.t -> Z.t -> (Z.t, undefined) result
(** [integer ty op a b] is [a op b] in the integer type [ty]. A signed result
    that [ty] does not have is an [Overflow], and an unsigned one wraps:

    {v
    2147483647 + 1, of int          Error Overflow
    4294967295u + 1, of unsigned    Ok 0
    1 / 0                           Error Division_by_zero
    -2147483648 / -1, of int        Error Overflow, as the quotient is too big
    1 << 32, of int                 Error Shift_count
    -1 << 1                         Error Shift_of_negative
    v}

    The count of a shift can have another type than [ty]: only its value counts.
*)

val negate : Integer.t -> Z.t -> (Z.t, undefined) result
(** [negate ty a] is [-a] in [ty]: an [Overflow] for the smallest value of a
    signed type, and wrapped for an unsigned one. *)

(** What the operators of floating types do where they have no number to give.
*)
type floating_rule =
  | At_run_time
      (** The result is that of IEEE 754: `1.0 / 0.0` is infinite, and `0.0 /
          0.0` is a NaN. This is for what the program computes, and for the
          initializer of a variable. *)
  | In_constant
      (** A division by zero and a result that is a NaN are errors, as in clang.
          This is for a `constexpr` constant, and wherever else a constant is
          needed. *)

val floating :
  floating_rule ->
  Floating.t ->
  Floating.operator ->
  Floating.value ->
  Floating.value ->
  (Floating.value, undefined) result
(** [floating rule ty op a b] is [a op b] in the floating type [ty]:

    {v
                            At_run_time     In_constant
    0.1 + 0.2               rounded         rounded
    1e300 * 1e300           infinity        infinity
    1.0 / 0.0               infinity        Error Division_by_zero
    0.0 / 0.0               NaN             Error Division_by_zero
    infinity - infinity     NaN             Error Not_a_number
    NaN + 1.0               NaN             Error Not_a_number
    v}

    Only the operators have this rule. `-x`, a comparison and a conversion of a
    NaN are fine in a constant too. *)

val truncate : Integer.t -> Floating.value -> (Z.t, undefined) result
(** [truncate ty value] is [value] without its fraction, as `(int)value` gives
    it. It is [Does_not_fit] if [ty] does not have that, as for `(int)1e30`, or
    for a NaN. *)
