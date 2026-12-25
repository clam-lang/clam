(** Constant expressions, as the initializer of a module's variable must be. *)

(** What C23 leaves undefined for the operators on `int`. *)
type undefined =
  | Overflow
  | Division_by_zero
  | Shift_count  (** negative, or not less than the width *)
  | Shift_of_negative  (** to the left *)

type error =
  | Not_constant
  | Undefined of undefined
  | Already_reported  (** the expression has an error of its own *)

val max_int32 : int
val eval : Typed.expr -> (Typed.constant, error) result

val truth : Typed.constant -> bool
(** As a condition. *)

val is_true : Typed.expr -> bool
(** Whether a condition is a constant that is true. One that was reported is
    taken to be, so that the end of a loop on it is not reported too. *)
