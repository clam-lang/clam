open Typed

type undefined = Overflow | Division_by_zero | Shift_count | Shift_of_negative
type error = Not_constant | Undefined of undefined | Already_reported

let ( let* ) = Result.bind
let min_int32 = -0x8000_0000
let max_int32 = 0x7fff_ffff

let int32 value =
  if value < min_int32 || value > max_int32 then Error (Undefined Overflow)
  else Ok (Int_value value)

let shift f a b =
  if b < 0 || b > 31 then Error (Undefined Shift_count) else int32 (f a b)

let arith (op : Operator.arith) a b =
  match op with
  | Add -> int32 (a + b)
  | Sub -> int32 (a - b)
  | Mul -> int32 (a * b)
  | (Div | Rem) when b = 0 -> Error (Undefined Division_by_zero)
  | (Div | Rem) when a = min_int32 && b = -1 -> Error (Undefined Overflow)
  | Div -> int32 (a / b)
  | Rem -> int32 (a mod b)
  | Shl when a < 0 -> Error (Undefined Shift_of_negative)
  | Shl -> shift ( lsl ) a b
  | Shr -> shift ( asr ) a b
  | Bit_and -> int32 (a land b)
  | Bit_xor -> int32 (a lxor b)
  | Bit_or -> int32 (a lor b)

let holds (op : Operator.compare) order =
  match op with
  | Lt -> order < 0
  | Gt -> order > 0
  | Le -> order <= 0
  | Ge -> order >= 0
  | Eq -> order = 0
  | Ne -> order <> 0

let truth = function
  | Int_value n -> n <> 0
  | Bool_value b -> b
  | Null_value -> false
  | Address _ -> true
  | Struct_value _ -> failwith "a struct as a condition"

let int_of = function
  | Int_value n -> n
  | Bool_value b -> Bool.to_int b
  | Null_value | Address _ | Struct_value _ ->
      failwith "arithmetic on what is not a number"

(* Whether two addresses are equal is left to the program. *)
let compare_constants op a b =
  match (a, b) with
  | (Int_value _ | Bool_value _), (Int_value _ | Bool_value _) ->
      Ok (Bool_value (holds op (Int.compare (int_of a) (int_of b))))
  | (Int_value _ | Bool_value _ | Null_value | Address _ | Struct_value _), _ ->
      Error Not_constant

let rec eval (e : expr) =
  match e.desc with
  | Int n -> Ok (Int_value n)
  | Bool b -> Ok (Bool_value b)
  | Negate { operand; _ } -> unary (fun n -> int32 (-n)) operand
  | Bit_not e -> unary (fun n -> int32 (lnot n)) e
  | Arith { op; lhs; rhs; _ } ->
      let* a = eval lhs in
      let* b = eval rhs in
      arith op (int_of a) (int_of b)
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

and unary f e =
  let* value = eval e in
  f (int_of value)

and condition e =
  let* value = eval e in
  Ok (Bool_value (truth value))

let is_true condition =
  match eval condition with
  | Ok value -> truth value
  | Error Already_reported -> true
  | Error (Not_constant | Undefined _) -> false
