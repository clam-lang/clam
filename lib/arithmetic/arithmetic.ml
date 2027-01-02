type undefined =
  | Overflow
  | Division_by_zero
  | Not_a_number
  | Shift_count
  | Shift_of_negative
  | Does_not_fit
  | No_enumerator
  | Out_of_bounds
  | Outside of Integer.range
  | Null_pointer

let ( let* ) = Result.bind

let checked ty value ~otherwise =
  if Integer.fits ty value then Ok value else Error otherwise

(* A signed result that the type does not have overflows. An unsigned one
   wraps. *)
let result ty value =
  match Integer.sign ty with
  | Signed -> checked ty value ~otherwise:Overflow
  | Unsigned -> Ok (Integer.wrap ty value)

let shift ty f a count =
  if Z.sign count < 0 || Z.geq count (Z.of_int (Integer.width ty)) then
    Error Shift_count
  else result ty (f a (Z.to_int count))

(* `a / b` or `a % b`. For the smallest `int`, both are undefined with a [b] of
   -1: the quotient is one more than the largest `int`. The remainder would fit,
   but C defines it only where the quotient does. *)
let divide ty f a b =
  if Z.equal b Z.zero then Error Division_by_zero
  else
    let* _ = result ty (Z.div a b) in
    result ty (f a b)

let integer ty (op : Operator.arith) a b =
  match op with
  | Add -> result ty (Z.add a b)
  | Sub -> result ty (Z.sub a b)
  | Mul -> result ty (Z.mul a b)
  | Div -> divide ty Z.div a b
  | Rem -> divide ty Z.rem a b
  | Shl when Z.sign a < 0 -> Error Shift_of_negative
  | Shl -> shift ty Z.shift_left a b
  | Shr -> shift ty Z.shift_right a b
  | Bit_and -> result ty (Z.logand a b)
  | Bit_xor -> result ty (Z.logxor a b)
  | Bit_or -> result ty (Z.logor a b)

let negate ty a = result ty (Z.neg a)

type floating_rule = At_run_time | In_constant

let is_nan value = Floating.compare Ne value value

let floating rule ty op a b =
  let value = Floating.apply ty op a b in
  match ((rule : floating_rule), (op : Floating.operator)) with
  | At_run_time, _ -> Ok value
  | In_constant, Div when Floating.compare Eq b Floating.zero ->
      Error Division_by_zero
  | In_constant, _ when is_nan value -> Error Not_a_number
  | In_constant, (Add | Sub | Mul | Div) -> Ok value

let truncate ty value =
  Floating.truncate ty value |> Option.to_result ~none:Does_not_fit
