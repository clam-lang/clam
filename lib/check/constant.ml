open Typed

type undefined =
  | Overflow
  | Division_by_zero
  | Shift_count
  | Shift_of_negative
  | Does_not_fit
  | No_enumerator
  | Out_of_bounds
  | Outside of Integer.range
  | Null_pointer

type error = Not_constant | Undefined of undefined | Already_reported

let ( let* ) = Result.bind
let int_value ty value = Int_value { ty; value }

(* The numbers are of any size ([Z.t]), so an operation is first done exactly,
   and then the result is looked at: does the type have it? *)
let checked ty value ~otherwise =
  if Integer.fits ty value then Ok (int_value ty value)
  else Error (Undefined otherwise)

(* The result of an operation. A signed one that the type does not have
   overflows. An unsigned one wraps. *)
let result ty value =
  match Integer.sign ty with
  | Signed -> checked ty value ~otherwise:Overflow
  | Unsigned -> Ok (int_value ty (Integer.wrap ty value))

let shift ty f a count =
  if Z.sign count < 0 || Z.geq count (Z.of_int (Integer.width ty)) then
    Error (Undefined Shift_count)
  else result ty (f a (Z.to_int count))

(* `a / b` or `a % b`. For the smallest `int`, both are undefined with a [b] of
   -1: the quotient is one more than the largest `int`. The remainder would fit,
   but C defines it only where the quotient does. *)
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
  | Integer ty | Enum { underlying = ty; _ } -> ty
  | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr | Function _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error
    ->
      failwith "an integer of another type"

let floating_value ty value = Floating_value { ty; value }

let floating_type (e : expr) =
  match e.ty with
  | Floating ty -> ty
  | Integer _ | Enum _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _
  | Slice _ | Error ->
      failwith "a floating number of another type"

let slice_element : Ty.t -> Ty.slot = function
  | Slice slice -> Ty.element slice
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Enum_union _ | Abstract _
  | Array _ | Error ->
      failwith "a slice of another type"

let union_of (e : expr) =
  match e.ty with
  | Enum_union id -> id
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Optional _ | Nullptr
  | Function _ | Enum _ | Struct _ | Union _ | Abstract _ | Array _ | Slice _
  | Error ->
      failwith "a case of another type"

let truth = function
  | Int_value { value; _ } -> not (Z.equal value Z.zero)
  | Floating_value { value; _ } -> Floating.compare Ne value Floating.zero
  | Bool_value b -> b
  | Null_value _ -> false
  | Function_address _ | Address _ | Text_value _ -> true
  | Struct_value _ | Union_value _ | Case_value _ | Array_value _ | Zero_value
  | Slice_value _ ->
      failwith "a condition that is not a number or a pointer"

let int_of = function
  | Int_value { value; _ } -> value
  | Bool_value b -> Z.of_int (Bool.to_int b)
  | Floating_value _ | Null_value _ | Function_address _ | Address _
  | Struct_value _ | Union_value _ | Case_value _ | Text_value _ | Array_value _
  | Zero_value | Slice_value _ ->
      failwith "an integer of another type"

let floating_of = function
  | Floating_value { value; _ } -> value
  | Int_value _ | Bool_value _ | Null_value _ | Function_address _ | Address _
  | Struct_value _ | Union_value _ | Case_value _ | Text_value _ | Array_value _
  | Zero_value | Slice_value _ ->
      failwith "a floating number of another type"

(* Whether two addresses are equal is left to the program. *)
let compare_constants op a b =
  match (a, b) with
  | (Int_value _ | Bool_value _), (Int_value _ | Bool_value _) ->
      Ok (Bool_value (Operator.holds op (Z.compare (int_of a) (int_of b))))
  | Floating_value a, Floating_value b ->
      Ok (Bool_value (Floating.compare op a.value b.value))
  | ( ( Int_value _ | Floating_value _ | Bool_value _ | Null_value _
      | Function_address _ | Address _ | Text_value _ | Struct_value _
      | Union_value _ | Case_value _ | Array_value _ | Zero_value
      | Slice_value _ ),
      _ ) ->
      Error Not_constant

let text (ty : Ty.t) units =
  match ty with
  | Pointer { pointee = Integer element; _ } ->
      Text_value { element; units; ty }
  | Slice slice ->
      let element = Ty.element slice in
      let length = List.length units in
      Slice_value { element; elements = Text_units units; length }
  | _ -> failwith "a string literal of another type"

let negate = function
  | Floating_value { ty; value } ->
      Ok (floating_value ty (Floating.negate value))
  | Int_value { ty; value } -> result ty (Z.neg value)
  | _ -> failwith "the negative of what is not a number"

let truncate ty value =
  Floating.truncate ty value
  |> Option.fold ~none:(Error (Undefined Does_not_fit)) ~some:(fun value ->
      Ok (int_value ty value))

let convert (into : Ty.t) value =
  match (into, value) with
  | Bool, _ -> Ok (Bool_value (truth value))
  | Integer ty, Floating_value { value; _ } -> truncate ty value
  | Integer ty, (Int_value _ | Bool_value _) ->
      Ok (int_value ty (Integer.wrap ty (int_of value)))
  | Floating ty, Floating_value { value; _ } ->
      Ok (floating_value ty (Floating.round ty value))
  | Floating ty, (Int_value _ | Bool_value _) ->
      Ok (floating_value ty (Floating.of_integer ty (int_of value)))
  (* Of a pointer and an integer, or to `void`. *)
  | _ -> Error Not_constant

(* Whether a constant can become an [into] without a cast. For a negative number
   in an unsigned type of 8 bits, the question is whether the signed type of 8
   bits has it: -128 is accepted, and -129 is not. *)
let fits (into : Ty.t) value =
  match (into, value) with
  | Integer ty, Int_value { value; _ } -> (
      Integer.fits ty value
      ||
      match Integer.sign ty with
      | Signed -> false
      | Unsigned ->
          Z.sign value < 0 && Z.numbits (Z.lognot value) < Integer.width ty)
  | Integer ty, Floating_value { value; _ } ->
      Option.is_some (Floating.to_integer ty value)
  | Floating ty, Floating_value { value; _ } ->
      Floating.is_finite (Floating.round ty value)
      || not (Floating.is_finite value)
  | _ -> true

type conversion = Fits | Becomes of constant | Has_no_value

let conversion value ~into =
  if fits into value then Fits
  else
    match convert into value with
    | Ok becomes -> Becomes becomes
    | Error _ -> Has_no_value

let is_enumerator (enumerators : Ty.enumerator list) value =
  let value = int_of value in
  enumerators
  |> List.exists (fun ({ value = other; _ } : Ty.enumerator) ->
      Z.equal value other)

let arith_on (ty : Ty.t) op a b =
  match (ty, Floating.operator op) with
  | Integer ty, _ -> arith ty op (int_of a) (int_of b)
  | Floating ty, Some op ->
      Ok
        (floating_value ty
           (Floating.apply ty op (floating_of a) (floating_of b)))
  | _ -> failwith "arithmetic on what is not a number"

(* The operand that is not known is taken to be 1, and only the errors that do
   not depend on it count. `x << 40` is tried as `1 << 40`. `x << 31` is tried
   as `1 << 31`, which overflows, but for an `x` of 0 it does not. *)
let undefined_with (ty : Ty.t) op ~lhs ~rhs =
  match ty with
  | Integer ty -> (
      match (lhs, rhs) with
      | None, Some rhs -> (
          match arith ty op Z.one (int_of rhs) with
          | Error (Undefined ((Division_by_zero | Shift_count) as undefined)) ->
              Some undefined
          | Ok _ | Error _ -> None)
      | Some lhs, None -> (
          match arith ty op (int_of lhs) Z.one with
          | Error (Undefined (Shift_of_negative as undefined)) -> Some undefined
          | Ok _ | Error _ -> None)
      | None, None | Some _, Some _ -> None)
  | _ -> None

let step_into address step = { address with path = address.path @ [ step ] }

let rec pointee : Ty.t -> Ty.slot = function
  | Pointer pointer -> Ty.pointee pointer
  | Optional ty -> pointee ty
  | Integer _ | Floating _ | Bool | Void | Nullptr | Function _ | Enum _
  | Struct _ | Union _ | Enum_union _ | Abstract _ | Array _ | Slice _ | Error
    ->
      failwith "what a value of another type points to"

(* An address through a pointer that was cast. For

     int x = 1;
     void* raw = (void* )(&x);

   the path is [ As void ]: the place `x`, seen as another type. *)
let seen_as into address ~(from : Ty.slot) =
  if Ty.slots_agree from into then address else step_into address (As into)

(* A pointer or a slice as one of another type. *)
let coerce value ~(from : Ty.t) ~(into : Ty.t) =
  match value with
  | Null_value _ -> Null_value into
  | Function_address { symbol; _ } -> Function_address { symbol; ty = into }
  | Text_value text -> Text_value { text with ty = into }
  | Address address ->
      Address (seen_as (pointee into) address ~from:(pointee from))
  | Slice_value ({ element = from; elements; _ } as slice) ->
      let element = slice_element into in
      let elements =
        match elements with
        | Starting_at first -> Starting_at (seen_as element first ~from)
        | Unnamed _ | Text_units _ -> elements
      in
      Slice_value { slice with element; elements }
  | Int_value _ | Floating_value _ | Bool_value _ | Struct_value _
  | Union_value _ | Case_value _ | Array_value _ | Zero_value ->
      value

(* The values of a braced initializer, each in its place. For

     Line b = { .to = { 3, 4 }, .from = { 1, 2 } };

   [values] has the one for `to` first, and the [Struct_value] the one for
   `from`. *)
let rec laid_out values = function
  | Value_at index -> values.(index)
  | Struct_of (_, parts) -> Struct_value (List.map (laid_out values) parts)
  | Union_of (_, member, part) ->
      Union_value { member; value = laid_out values part }
  | Array_of (_, elements) -> Array_value (List.map (laid_out values) elements)

let rec eval (e : expr) =
  match e.kind with
  | Int value -> Ok (int_value (integer_type e) value)
  | Floating value -> Ok (floating_value (floating_type e) value)
  | Bool b -> Ok (Bool_value b)
  | Negate { operand; _ } ->
      let* value = eval operand in
      negate value
  | Bit_not operand ->
      let* value = eval operand in
      let ty = integer_type e in
      Ok (int_value ty (Integer.wrap ty (Z.lognot (int_of value))))
  | Convert { value; _ } ->
      let* value = eval value in
      convert e.ty value
  | In_range { value; range; _ } ->
      let* value = eval value in
      if Integer.is_in range (int_of value) then Ok value
      else Error (Undefined (Outside range))
  | Assert_present { pointer; _ } ->
      let* pointer = eval pointer in
      if truth pointer then Ok pointer else Error (Undefined Null_pointer)
  | To_enum { value; enumerators; _ } ->
      let* value = eval value in
      if is_enumerator enumerators value then
        Ok (int_value (integer_type e) (int_of value))
      else Error (Undefined No_enumerator)
  | Arith { op; lhs; rhs; _ } ->
      let* a = eval lhs in
      let* b = eval rhs in
      arith_on e.ty op a b
  | Compare { op; lhs; rhs } ->
      let* a = eval lhs in
      let* b = eval rhs in
      compare_constants op a b
  | Not e ->
      let* value = eval e in
      Ok (Bool_value (not (truth value)))
  | Logical_and (a, b) ->
      let* a = eval a in
      if truth a then condition b else Ok (Bool_value false)
  | Logical_or (a, b) ->
      let* a = eval a in
      if truth a then Ok (Bool_value true) else condition b
  | Conditional { condition; then_; else_ } ->
      let* value = eval condition in
      eval (if truth value then then_ else else_)
  | Null -> Ok (Null_value e.ty)
  | Function symbol -> Ok (Function_address { symbol; ty = e.ty })
  | Text units -> Ok (text e.ty units)
  | Address_of place ->
      let* address = address place in
      Ok (Address address)
  | Coerce operand ->
      let* value = eval operand in
      Ok (coerce value ~from:operand.ty ~into:e.ty)
  | Members { values; layout } ->
      let* values = eval_all values in
      Ok (laid_out (Array.of_list values) layout)
  | Case_of { case; payload = None } ->
      Ok (Case_value { union = union_of e; case; payload = None })
  | Case_of { case; payload = Some payload } ->
      let* payload = eval payload in
      Ok (Case_value { union = union_of e; case; payload = Some payload })
  | Null_coalesce { value; default } ->
      let* value = eval value in
      if truth value then Ok value else eval default
  | Zeroes -> Ok Zero_value
  | Slice_literal { values; elements } ->
      let* values = eval_all values in
      let values = Array.of_list values in
      Ok
        (Slice_value
           {
             element = slice_element e.ty;
             elements = Unnamed (List.map (laid_out values) elements);
             length = List.length elements;
           })
  | Part { base; low; high; _ } ->
      part base low high ~element:(slice_element e.ty)
  | Load _ | Member_of _ | Element_of _ | Length_of _ | Pointer_of _ | Call _
  | Step _ ->
      Error Not_constant
  | Invalid -> Error Already_reported

and eval_all es =
  let* values =
    es
    |> List.fold ~init:(Ok []) (fun values e ->
        let* values = values in
        let* value = eval e in
        Ok (value :: values))
  in
  Ok (List.rev values)

and address = function
  | Variable variable -> Ok { variable; path = [] }
  | Deref pointer -> (
      let* pointer = eval pointer in
      match pointer with
      | Address address -> Ok address
      | Int_value _ | Floating_value _ | Bool_value _ | Null_value _
      | Function_address _ | Text_value _ | Struct_value _ | Union_value _
      | Case_value _ | Array_value _ | Zero_value | Slice_value _ ->
          Error Not_constant)
  | Member (place, member) ->
      let* base = address place in
      Ok (step_into base (To_member member))
  | Element { base = In_array { place; length }; index; _ } ->
      let* base = address place in
      let* index = position index ~at_most:(length - 1) in
      Ok (step_into base (To_element index))
  | Element { base = In_slice _ | At_pointer _; _ } -> Error Not_constant

(* An index, or a bound of a slice. *)
and position e ~at_most =
  let* value = eval e in
  let value = int_of value in
  if Z.sign value < 0 || Z.gt value (Z.of_int at_most) then
    Error (Undefined Out_of_bounds)
  else Ok (Z.to_int value)

and part base low high ~element =
  match base with
  | In_slice _ | At_pointer _ -> Error Not_constant
  | In_array { place; length } ->
      let bound e ~default ~at_most =
        match e with None -> Ok default | Some e -> position e ~at_most
      in
      let* base = address place in
      let* high = bound high ~default:length ~at_most:length in
      let* low = bound low ~default:0 ~at_most:high in
      let first = step_into base (To_element low) in
      let elements = Starting_at first in
      Ok (Slice_value { element; elements; length = high - low })

and condition e =
  let* value = eval e in
  Ok (Bool_value (truth value))

let is_null_constant (e : expr) =
  match (e.ty, eval e) with
  | Integer _, Ok value -> not (truth value)
  | _, (Ok _ | Error _) -> false

let is_true condition =
  match eval condition with
  | Ok value -> truth value
  | Error Already_reported -> true
  | Error (Not_constant | Undefined _) -> false
