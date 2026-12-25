open Typed

type undefined =
  | Overflow
  | Division_by_zero
  | Shift_count
  | Shift_of_negative
  | Does_not_fit

type error = Not_constant | Undefined of undefined | Already_reported

let ( let* ) = Result.bind
let int_value ty value = Int_value { ty; value }

let checked ty value ~otherwise =
  if Integer.fits ty value then Ok (int_value ty value)
  else Error (Undefined otherwise)

(* The result of an operation. *)
let result ty value =
  match Integer.sign ty with
  | Signed -> checked ty value ~otherwise:Overflow
  | Unsigned -> Ok (int_value ty (Integer.wrap ty value))

let shift ty f a count =
  if Z.sign count < 0 || Z.geq count (Z.of_int (Integer.width ty)) then
    Error (Undefined Shift_count)
  else result ty (f a (Z.to_int count))

let divide ty f a b =
  if Z.equal b Z.zero then Error (Undefined Division_by_zero)
  else
    let* _ = result ty (Z.div a b) in
    result ty (f a b)

let arith ty (op : Operator.arith) a b =
  match op with
  | Add -> result ty (Z.add a b)
  | Sub -> result ty (Z.sub a b)
  | Mul -> result ty (Z.mul a b)
  | Div -> divide ty Z.div a b
  | Rem -> divide ty Z.rem a b
  | Shl when Z.sign a < 0 -> Error (Undefined Shift_of_negative)
  | Shl -> shift ty Z.shift_left a b
  | Shr -> shift ty Z.shift_right a b
  | Bit_and -> result ty (Z.logand a b)
  | Bit_xor -> result ty (Z.logxor a b)
  | Bit_or -> result ty (Z.logor a b)

let integer_type (e : expr) =
  match e.ty with
  | Integer ty -> ty
  | Bool | Void | Pointer _ | Optional _ | Nullptr | Struct _ | Error ->
      failwith "an integer of another type"

let holds (op : Operator.compare) order =
  match op with
  | Lt -> order < 0
  | Gt -> order > 0
  | Le -> order <= 0
  | Ge -> order >= 0
  | Eq -> order = 0
  | Ne -> order <> 0

let truth = function
  | Int_value { value; _ } -> not (Z.equal value Z.zero)
  | Bool_value b -> b
  | Null_value -> false
  | Address _ -> true
  | Struct_value _ -> failwith "a struct as a condition"

let int_of = function
  | Int_value { value; _ } -> value
  | Bool_value b -> Z.of_int (Bool.to_int b)
  | Null_value | Address _ | Struct_value _ ->
      failwith "arithmetic on what is not a number"

(* Whether two addresses are equal is left to the program. *)
let compare_constants op a b =
  match (a, b) with
  | (Int_value _ | Bool_value _), (Int_value _ | Bool_value _) ->
      Ok (Bool_value (holds op (Z.compare (int_of a) (int_of b))))
  | (Int_value _ | Bool_value _ | Null_value | Address _ | Struct_value _), _ ->
      Error Not_constant

let rec eval (e : expr) =
  match e.desc with
  | Int value -> Ok (int_value (integer_type e) value)
  | Bool b -> Ok (Bool_value b)
  | Negate { operand; _ } ->
      let* value = eval operand in
      result (integer_type e) (Z.neg (int_of value))
  | Bit_not operand ->
      let* value = eval operand in
      let ty = integer_type e in
      Ok (int_value ty (Integer.wrap ty (Z.lognot (int_of value))))
  | Convert operand ->
      let* value = eval operand in
      let ty = integer_type e in
      Ok (int_value ty (Integer.wrap ty (int_of value)))
  | Narrow { value; _ } ->
      let* value = eval value in
      checked (integer_type e) (int_of value) ~otherwise:Does_not_fit
  | Arith { op; lhs; rhs; _ } ->
      let* a = eval lhs in
      let* b = eval rhs in
      arith (integer_type e) op (int_of a) (int_of b)
  | Compare (op, a, b) ->
      let* a = eval a in
      let* b = eval b in
      compare_constants op a b
  | Not e ->
      let* value = eval e in
      Ok (Bool_value (not (truth value)))
  | And (a, b) ->
      let* a = eval a in
      if truth a then condition b else Ok (Bool_value false)
  | Or (a, b) ->
      let* a = eval a in
      if truth a then Ok (Bool_value true) else condition b
  | Conditional { condition; then_; else_ } ->
      let* value = eval condition in
      eval (if truth value then then_ else else_)
  | Null -> Ok Null_value
  | Address_of place -> address place
  | Coerce e -> eval e
  | Members members -> struct_value members
  | Default { value; default } ->
      let* value = eval value in
      if truth value then Ok value else eval default
  | Load _ | Member_of _ | Call _ | Step _ | Assert_present _ ->
      Error Not_constant
  | Invalid -> Error Already_reported

and address = function
  | Variable variable -> Ok (Address { variable; members = [] })
  | Deref pointer -> eval pointer
  | Member (place, member) -> (
      let* base = address place in
      match base with
      | Address { variable; members } ->
          Ok (Address { variable; members = members @ [ member ] })
      | Int_value _ | Bool_value _ | Null_value | Struct_value _ ->
          Error Not_constant)

and struct_value members =
  let* values =
    members
    |> List.fold ~init:(Ok []) (fun values ((member : member), e) ->
        let* values = values in
        let* value = eval e in
        Ok ((member.index, value) :: values))
  in
  let in_order (a, _) (b, _) = Int.compare a b in
  Ok
    (Struct_value
       (List.sort in_order values |> List.map (fun (_, value) -> value)))

and condition e =
  let* value = eval e in
  Ok (Bool_value (truth value))

let is_true condition =
  match eval condition with
  | Ok value -> truth value
  | Error Already_reported -> true
  | Error (Not_constant | Undefined _) -> false
