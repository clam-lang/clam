(** Constant expressions, as the initializer of a module's variable must be. *)

(** What C23 leaves undefined for the operators on integers, and what else is
    checked. *)
type undefined =
  | Overflow
  | Division_by_zero
  | Shift_count  (** negative, or not less than the width *)
  | Shift_of_negative  (** to the left *)
  | Does_not_fit  (** in the integer type a floating number is converted to *)
  | No_enumerator  (** has the operand of a [#to_enum] as its value *)
  | Out_of_bounds  (** of an array *)
  | Outside of Integer.range  (** the values of a bit-field *)
  | Null_pointer  (** is the operand of [p!] *)

type error =
  | Not_constant
  | Undefined of undefined
  | Already_reported  (** the expression has an error of its own *)

val eval : Typed.expr -> (Typed.constant, error) result

val undefined_with :
  Ty.t ->
  Operator.arith ->
  lhs:Typed.constant option ->
  rhs:Typed.constant option ->
  undefined option
(** What is undefined with one known operand, whatever the other is. *)

val converted_badly : Typed.constant -> into:Ty.t -> Typed.constant option
(** What a number becomes in a type of numbers that it does not fit. Rounding is
    not that, nor is making a `bool`. A negative integer fits an unsigned type
    if the signed one of that width has it, as in `unsigned all = -1;`. *)

val position : Typed.expr -> at_most:int -> (int, error) result
(** An index, or a bound of a slice. *)

val int_of : Typed.constant -> Z.t
(** Of an integer or a `bool`. *)

val truth : Typed.constant -> bool
(** As a condition. *)

val is_true : Typed.expr -> bool
(** Whether a condition is a constant that is true. One that was reported is
    taken to be, so that the end of a loop on it is not reported too. *)
