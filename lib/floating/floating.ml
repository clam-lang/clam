type t = Float | Double

let equal (a : t) b = a = b
let round_to_float value = Int32.float_of_bits (Int32.bits_of_float value)
let is_odd value = Int64.equal (Int64.logand (Int64.bits_of_float value) 1L) 1L

(* The `double` on the side of a value between two that is odd. Rounding it to
   a `float` gives what rounding the value itself does, which the nearest
   `double` does not. *)
let odd_neighbour text nearest =
  match Q.compare (Q.of_string text) (Q.of_float nearest) with
  | 0 -> nearest
  | _ when is_odd nearest -> nearest
  | order -> if order > 0 then Float.succ nearest else Float.pred nearest

(* Far from every `float`, where the exact value could take a lot of memory. *)
let is_far value = value = 0. || value < 0x1p-160 || value > 0x1p160

let of_literal ty text =
  let nearest = float_of_string text in
  match ty with
  | Double -> nearest
  | Float when is_far nearest -> round_to_float nearest
  | Float -> round_to_float (odd_neighbour text nearest)

let round ty value =
  match ty with Double -> value | Float -> round_to_float value

let has ty value =
  let nearest = round ty (Z.to_float value) in
  Float.is_finite nearest && Z.equal (Z.of_float nearest) value

let contains outer inner =
  match (outer, inner) with
  | Double, (Float | Double) | Float, Float -> true
  | Float, Double -> false

(* The bits of a significand. *)
let precision = function Float -> 24 | Double -> 53

let contains_integers ty integer =
  let value_bits =
    match Integer.sign integer with
    | Signed -> Integer.width integer - 1
    | Unsigned -> Integer.width integer
  in
  value_bits <= precision ty

let truncate integer value =
  if Float.is_finite value then
    let whole = Z.of_float value in
    if Integer.fits integer whole then Some whole else None
  else None

let to_integer integer value =
  truncate integer value
  |> Option.and_then (fun whole ->
      if Z.to_float whole = value then Some whole else None)

type range = { above : float; below : float }

(* One less than the smallest value of 64 bits is no `double`. *)
let truncatable integer =
  let smallest = Integer.min integer in
  let above =
    if has Double (Z.pred smallest) then Z.to_float (Z.pred smallest)
    else Float.pred (Z.to_float smallest)
  in
  { above; below = Z.to_float (Z.succ (Integer.max integer)) }

type operator = Add | Sub | Mul | Div

let operator : Operator.arith -> operator option = function
  | Add -> Some Add
  | Sub -> Some Sub
  | Mul -> Some Mul
  | Div -> Some Div
  | Rem | Shl | Shr | Bit_and | Bit_xor | Bit_or -> None

let operator_text = function Add -> "+" | Sub -> "-" | Mul -> "*" | Div -> "/"

(* A `double` has more than twice the bits of a `float`, so rounding the result
   of one of these twice is the same as rounding it once. *)
let apply ty op a b =
  round ty
    (match op with
    | Add -> a +. b
    | Sub -> a -. b
    | Mul -> a *. b
    | Div -> a /. b)

(* Nothing is equal to a NaN, or in any order with it. *)
let compare (op : Operator.compare) (a : float) (b : float) =
  match op with
  | Lt -> a < b
  | Gt -> a > b
  | Le -> a <= b
  | Ge -> a >= b
  | Eq -> a = b
  | Ne -> a <> b

let pp ppf ty =
  Format.pp_print_string ppf
    (match ty with Float -> "float" | Double -> "double")
