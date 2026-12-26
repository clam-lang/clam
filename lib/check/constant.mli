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

type conversion =
  | Fits
  | Becomes of Typed.constant  (** another number, which a cast gives *)
  | Has_no_value  (** in that type, so that a cast fails too *)

val conversion : Typed.constant -> into:Ty.t -> conversion
(** What a number is in another type of numbers. One that is only rounded fits,
    as does one that is made a `bool`. A negative integer fits an unsigned type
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
