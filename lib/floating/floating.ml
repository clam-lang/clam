type extended = Same_as_double | Extended_80 | Quadruple
type t = Float | Double | Long_double of extended

let equal (a : t) b = a = b

type sign = Positive | Negative

(* [significand * 2 ^ exponent]. The significand is odd, so that a value is
   written in one way: 3 is [3 * 2 ^ 0], 12 is [3 * 2 ^ 2] and 0.75 is
   [3 * 2 ^ -2]. *)
type finite = { significand : Z.t; exponent : int }
type magnitude = Zero | Finite of finite | Infinite

type value =
  | Number of { sign : sign; magnitude : magnitude }
  | Not_a_number of sign

(* The bits of a significand, the exponent of the smallest number, and the one
   of the smallest power of two that is too large.

   A `float` has 24 bits, and its smallest number is 2 to the power -149. Close
   to that a number has fewer bits, as none has a bit below that one. *)
type format = { precision : int; smallest : int; limit : int }

let format = function
  | Float -> { precision = 24; smallest = -149; limit = 128 }
  | Double | Long_double Same_as_double ->
      { precision = 53; smallest = -1074; limit = 1024 }
  | Long_double Extended_80 ->
      { precision = 64; smallest = -16445; limit = 16384 }
  | Long_double Quadruple ->
      { precision = 113; smallest = -16494; limit = 16384 }

let precision ty = (format ty).precision
let opposite = function Positive -> Negative | Negative -> Positive
let sign_of negative = if negative then Negative else Positive
let times a b = if a = b then Positive else Negative
let zero = Number { sign = Positive; magnitude = Zero }

let one =
  Number
    {
      sign = Positive;
      magnitude = Finite { significand = Z.one; exponent = 0 };
    }

(* What `0.0 / 0.0` is. IEC 60559 leaves its sign open. *)
let not_a_number = Not_a_number Positive

let is_finite = function
  | Number { magnitude = Zero | Finite _; _ } -> true
  | Number { magnitude = Infinite; _ } | Not_a_number _ -> false

let is_negative = function
  | Number { sign; _ } | Not_a_number sign -> sign = Negative

let negate = function
  | Number { sign; magnitude } -> Number { sign = opposite sign; magnitude }
  | Not_a_number sign -> Not_a_number (opposite sign)

let normal significand exponent =
  if Z.equal significand Z.zero then Zero
  else
    let zeros = Z.trailing_zeros significand in
    Finite
      {
        significand = Z.shift_right significand zeros;
        exponent = exponent + zeros;
      }

(* [value * 2 ^ count], and [value] itself for a negative count. A caller has a
   fraction, and instead of dividing one side by a power of two it multiplies
   the other side by it: only one of [shifted a count] and [shifted b (-count)]
   is a shift. *)
let shifted value count = Z.shift_left value (max 0 count)

(* The nearest number to [numerator / denominator], which are positive, and of
   two as near the one whose last bit is zero.

   It finds the exponent that leaves an integer of [precision] bits, divides,
   and rounds by what is left over. For 1 / 10 as a `float`, which has 24 bits:

     top         -4     2 ^ -4 <= 1/10 < 2 ^ -3
     exponent    -27    -4 - 24 + 1, so that the quotient has 24 bits
     quotient    13421772, and 8 left over, from 2 ^ 27 / 10
     is_up       true, as 8 is more than half of 10
     result      13421773 * 2 ^ -27, which is 0x1.99999ap-4

   [exponent] is never less than [smallest]: a number close to zero gets fewer
   bits instead. If rounding up gives one bit more, the number is a power of
   two, which [normal] writes as any other. *)
let nearest ty numerator denominator =
  let { precision; smallest; limit } = format ty in
  let estimate = Z.numbits numerator - Z.numbits denominator in
  let reaches power =
    Z.geq (shifted numerator (-power)) (shifted denominator power)
  in
  let top = if reaches estimate then estimate else estimate - 1 in
  let exponent = max smallest (top - precision + 1) in
  let divisor = shifted denominator exponent in
  let quotient, rest = Z.ediv_rem (shifted numerator (-exponent)) divisor in
  let is_up =
    match Z.compare (Z.shift_left rest 1) divisor with
    | 0 -> Z.is_odd quotient
    | order -> order > 0
  in
  let significand = if is_up then Z.succ quotient else quotient in
  if Z.numbits significand + exponent > limit then Infinite
  else normal significand exponent

(* The nearest number to [significand * 2 ^ exponent]. *)
let nearest_scaled ty significand exponent =
  if Z.equal significand Z.zero then Zero
  else nearest ty (shifted significand exponent) (shifted Z.one (-exponent))

let round ty = function
  | Number { sign; magnitude = Finite { significand; exponent } } ->
      Number { sign; magnitude = nearest_scaled ty significand exponent }
  | (Number { magnitude = Zero | Infinite; _ } | Not_a_number _) as value ->
      value

let exact_integer value =
  Number
    { sign = sign_of (Z.sign value < 0); magnitude = normal (Z.abs value) 0 }

let of_integer ty value = round ty (exact_integer value)
let has ty value = of_integer ty value = exact_integer value

let of_float value =
  match Float.classify_float value with
  | FP_nan -> Not_a_number (sign_of (Float.sign_bit value))
  | FP_infinite -> Number { sign = sign_of (value < 0.); magnitude = Infinite }
  | FP_zero | FP_normal | FP_subnormal ->
      let fraction, exponent = Float.frexp (Float.abs value) in
      let significand = Z.of_float (Float.ldexp fraction 53) in
      Number
        {
          sign = sign_of (Float.sign_bit value);
          magnitude = normal significand (exponent - 53);
        }

(* Literals *)

(* The parts of a constant: `1.5e-3` has the digits 15, one of them after the
   point, and the exponent -3. So it is [15 * 10 ^ (-3 - 1)]. *)
type literal = { digits : string; after_point : int; exponent : int }

(* An exponent that is too long for an [int] is as good as any large one. *)
let exponent_of text =
  let huge = 1_000_000_000 in
  match int_of_string_opt text with
  | Some exponent -> max (-huge) (min huge exponent)
  | None -> if String.starts_with ~prefix:"-" text then -huge else huge

(* [marker] is what comes before the exponent: `e`, or `p` if the digits are
   hexadecimal. The text is in lower case. *)
let literal text ~marker =
  let number, exponent =
    match String.index_opt text marker with
    | None -> (text, 0)
    | Some at ->
        let written = String.drop (at + 1) text in
        let written =
          if String.starts_with ~prefix:"+" written then String.drop 1 written
          else written
        in
        (String.take at text, exponent_of written)
  in
  match String.index_opt number '.' with
  | None -> { digits = number; after_point = 0; exponent }
  | Some at ->
      let fraction = String.drop (at + 1) number in
      {
        digits = Format.asprintf "%s%s" (String.take at number) fraction;
        after_point = String.length fraction;
        exponent;
      }

let digits_value base digits =
  if String.equal digits "" then Z.zero else Z.of_string_base base digits

(* A number whose exponent is beyond this, on either side, is infinite or zero
   in every type. That is decided from the exponent alone, as the exact value of
   `1e999999999` would take a lot of memory. *)
let furthest = 20_000

(* A hexadecimal digit is four bits, so each one after the point lowers the
   exponent by four. *)
let hexadecimal ty text =
  let { digits; after_point; exponent } =
    literal (String.drop 2 text) ~marker:'p'
  in
  let significand = digits_value 16 digits in
  let exponent = exponent - (4 * after_point) in
  let top = Z.numbits significand + exponent in
  if Z.equal significand Z.zero || top < -furthest then Zero
  else if top > furthest then Infinite
  else nearest_scaled ty significand exponent

(* A power of ten is not one of two, so this is a fraction: `1.5e-3` is
   15 over 10 ^ 4, and `1.5e3` is 15 * 10 ^ 2 over 1. *)
let decimal ty text =
  let { digits; after_point; exponent } = literal text ~marker:'e' in
  let value = digits_value 10 digits in
  let exponent = exponent - after_point in
  let top = String.length (Z.to_string value) + exponent in
  if Z.equal value Z.zero || top < -furthest then Zero
  else if top > furthest then Infinite
  else
    let power = Z.pow (Z.of_int 10) (abs exponent) in
    if exponent < 0 then nearest ty value power
    else nearest ty (Z.mul value power) Z.one

let of_literal ty text =
  let text = String.lowercase_ascii text in
  let magnitude =
    if String.starts_with ~prefix:"0x" text then hexadecimal ty text
    else decimal ty text
  in
  Number { sign = Positive; magnitude }

let wider a b =
  match (a, b) with
  | (Long_double _ as wider), _ | _, (Long_double _ as wider) -> wider
  | Double, (Float | Double) | Float, Double -> Double
  | Float, Float -> Float

(* Conversions to integers *)

let signed sign value =
  match sign with Positive -> value | Negative -> Z.neg value

let truncate integer = function
  | Number { magnitude = Zero; _ } -> Some Z.zero
  | Number { sign; magnitude = Finite { significand; exponent } } ->
      let top = Z.numbits significand + exponent in
      if top > furthest then None
      else
        let whole =
          if exponent >= 0 then Z.shift_left significand exponent
          else Z.shift_right significand (-exponent)
        in
        let whole = signed sign whole in
        if Integer.fits integer whole then Some whole else None
  | Number { magnitude = Infinite; _ } | Not_a_number _ -> None

let is_whole = function
  | Number { magnitude = Zero; _ } -> true
  | Number { magnitude = Finite { exponent; _ }; _ } -> exponent >= 0
  | Number { magnitude = Infinite; _ } | Not_a_number _ -> false

let to_integer integer value =
  if is_whole value then truncate integer value else None

type range = { greater_than : value; less_than : value }

(* One less than the smallest value of 64 bits is no `double`: the next one is
   further by a step of the type. A `double` keeps 53 bits, and the smallest
   `long` is a number of 64, so there the step is 2 ^ (64 - 53), or 2048. *)
let truncatable integer ~from =
  let smallest = Integer.min integer in
  let greater_than =
    if has from (Z.pred smallest) then Z.pred smallest
    else
      let step = Z.numbits smallest - (format from).precision in
      Z.sub smallest (Z.shift_left Z.one step)
  in
  {
    greater_than = exact_integer greater_than;
    less_than = exact_integer (Z.succ (Integer.max integer));
  }

(* Arithmetic *)

type operator = Add | Sub | Mul | Div

let operator : Operator.arith -> operator option = function
  | Add -> Some Add
  | Sub -> Some Sub
  | Mul -> Some Mul
  | Div -> Some Div
  | Rem | Shl | Shr | Bit_and | Bit_xor | Bit_or -> None

let operator_text = function Add -> "+" | Sub -> "-" | Mul -> "*" | Div -> "/"

(* Two finite numbers as integers with one exponent, the lower of the two: 3 and
   1.25, which are [3 * 2 ^ 0] and [5 * 2 ^ -2], are 12 and 5 with the exponent
   -2. *)
let aligned (a_sign, (a : finite)) (b_sign, (b : finite)) =
  let exponent = min a.exponent b.exponent in
  let part sign ({ significand; exponent = own } : finite) =
    signed sign (Z.shift_left significand (own - exponent))
  in
  (part a_sign a, part b_sign b, exponent)

let add ty a b =
  match (a, b) with
  | (Not_a_number _ as nan), _ | _, (Not_a_number _ as nan) -> nan
  | ( Number { sign = a; magnitude = Infinite },
      Number { sign = b; magnitude = Infinite } )
    when a <> b ->
      not_a_number
  | (Number { magnitude = Infinite; _ } as infinite), _
  | _, (Number { magnitude = Infinite; _ } as infinite) ->
      infinite
  | Number { sign = a; magnitude = Zero }, Number { sign = b; magnitude = Zero }
    ->
      Number { sign = (if a = b then a else Positive); magnitude = Zero }
  | Number { magnitude = Zero; _ }, other
  | other, Number { magnitude = Zero; _ } ->
      round ty other
  | ( Number { sign = a_sign; magnitude = Finite a },
      Number { sign = b_sign; magnitude = Finite b } ) ->
      let a, b, exponent = aligned (a_sign, a) (b_sign, b) in
      let sum = Z.add a b in
      Number
        {
          sign = sign_of (Z.sign sum < 0);
          magnitude = nearest_scaled ty (Z.abs sum) exponent;
        }

let multiply ty a b =
  match (a, b) with
  | (Not_a_number _ as nan), _ | _, (Not_a_number _ as nan) -> nan
  | Number a, Number b -> (
      let result magnitude = Number { sign = times a.sign b.sign; magnitude } in
      match (a.magnitude, b.magnitude) with
      | Infinite, Zero | Zero, Infinite -> not_a_number
      | Infinite, _ | _, Infinite -> result Infinite
      | Zero, _ | _, Zero -> result Zero
      | Finite a, Finite b ->
          let significand = Z.mul a.significand b.significand in
          result (nearest_scaled ty significand (a.exponent + b.exponent)))

let divide ty a b =
  match (a, b) with
  | (Not_a_number _ as nan), _ | _, (Not_a_number _ as nan) -> nan
  | Number a, Number b -> (
      let result magnitude = Number { sign = times a.sign b.sign; magnitude } in
      match (a.magnitude, b.magnitude) with
      | Infinite, Infinite | Zero, Zero -> not_a_number
      | Infinite, _ | _, Zero -> result Infinite
      | Zero, _ | _, Infinite -> result Zero
      | Finite a, Finite b ->
          let exponent = a.exponent - b.exponent in
          result
            (nearest ty
               (shifted a.significand exponent)
               (shifted b.significand (-exponent))))

(* `a - b` is not `a + -b` for a NaN: only `-` with one operand changes its sign. *)
let subtract ty a b =
  match b with Not_a_number _ -> add ty a b | Number _ -> add ty a (negate b)

let apply ty = function
  | Add -> add ty
  | Sub -> subtract ty
  | Mul -> multiply ty
  | Div -> divide ty

(* [None] with a NaN, which is in no order with anything. *)
let order a b =
  let rank sign = match sign with Positive -> 1 | Negative -> -1 in
  match (a, b) with
  | Not_a_number _, _ | _, Not_a_number _ -> None
  | Number { magnitude = Zero; _ }, Number { magnitude = Zero; _ } -> Some 0
  | ( Number { sign = a_sign; magnitude = Finite a },
      Number { sign = b_sign; magnitude = Finite b } ) ->
      let a, b, _ = aligned (a_sign, a) (b_sign, b) in
      Some (Z.compare a b)
  | ( Number { sign = a; magnitude = Infinite },
      Number { sign = b; magnitude = Infinite } ) ->
      Some (Int.compare (rank a) (rank b))
  | Number { sign; magnitude = Infinite }, _
  | Number { sign; magnitude = Finite _ }, Number { magnitude = Zero; _ } ->
      Some (rank sign)
  | _, Number { sign; magnitude = Infinite }
  | Number { magnitude = Zero; _ }, Number { sign; magnitude = Finite _ } ->
      Some (-rank sign)

let compare (op : Operator.compare) a b =
  match (order a b, op) with
  | None, Ne -> true
  | None, (Lt | Gt | Le | Ge | Eq) -> false
  | Some order, _ -> Operator.holds op order

(* Text *)

let pp ppf ty =
  Format.pp_print_string ppf
    (match ty with
    | Float -> "float"
    | Double -> "double"
    | Long_double _ -> "long double")

(* The first digit is the first bit, and the others are of four bits. Zeros are
   added at the end to fill the last one: 3 has the bits 1 1, so after the first
   bit there is 1000, which is 8, and it is printed as [0x1.8p+1]. *)
let pp_finite ppf { significand; exponent } =
  let after = Z.numbits significand - 1 in
  let digits = (after + 3) / 4 in
  let fraction =
    Z.shift_left
      (Z.sub significand (Z.shift_left Z.one after))
      ((4 * digits) - after)
  in
  let pp_fraction ppf () =
    if digits > 0 then
      Format.fprintf ppf ".%s"
        (Z.format (Format.asprintf "%%0%dx" digits) fraction)
  in
  Format.fprintf ppf "0x1%ap%+d" pp_fraction () (exponent + after)

let pp_value ppf = function
  | Not_a_number Positive -> Format.pp_print_string ppf "nan"
  | Not_a_number Negative -> Format.pp_print_string ppf "-nan"
  | Number { sign; magnitude } -> (
      if sign = Negative then Format.pp_print_char ppf '-';
      match magnitude with
      | Zero -> Format.pp_print_string ppf "0x0p+0"
      | Finite finite -> pp_finite ppf finite
      | Infinite -> Format.pp_print_string ppf "infinity")
