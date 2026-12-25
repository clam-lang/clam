(** Constant expressions, as the initializer of a module's variable must be. *)

(** What C23 leaves undefined for the operators on integers, and a [#narrow]. *)
type undefined =
  | Overflow
  | Division_by_zero
  | Shift_count  (** negative, or not less than the width *)
  | Shift_of_negative  (** to the left *)
  | Does_not_fit  (** in the type of a [#narrow] *)
  | No_enumerator  (** has the operand of a [#to_enum] as its value *)
  | Out_of_bounds  (** of an array *)

type error =
  | Not_constant
  | Undefined of undefined
  | Already_reported  (** the expression has an error of its own *)

val eval : Typed.expr -> (Typed.constant, error) result

val int_of : Typed.constant -> Z.t
(** Of an integer or a `bool`. *)

val truth : Typed.constant -> bool
(** As a condition. *)

val is_true : Typed.expr -> bool
(** Whether a condition is a constant that is true. One that was reported is
    taken to be, so that the end of a loop on it is not reported too. *)
