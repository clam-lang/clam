module Body_id = Symbol.Body_id

type t = { size : Z.t; alignment : int }

let limit = Z.shift_left Z.one 60
let is_too_large { size; _ } = Z.geq size limit
let scalar bytes = { size = Z.of_int bytes; alignment = bytes }
let nothing = { size = Z.zero; alignment = 1 }
let pointer = scalar 8
let bool = scalar 1

let round_up size ~multiple =
  let multiple = Z.of_int multiple in
  Z.mul (Z.cdiv size multiple) multiple

let of_floating : Floating.t -> t = function
  | Float -> scalar 4
  | Double | Long_double Same_as_double -> scalar 8
  | Long_double (Extended_80 | Quadruple) -> scalar 16

let of_integer ty = scalar (Integer.width ty / 8)

(* With the padding at the end, so that the next one after it in an array is
   aligned. *)
let whole { size; alignment } =
  { size = round_up size ~multiple:alignment; alignment }

(* What the members so far, [before], are with [member] after them. Padding goes
   between the two if [before] does not end at a multiple of its alignment. *)
let after before member =
  let start = round_up before.size ~multiple:member.alignment in
  {
    size = Z.add start member.size;
    alignment = Int.max before.alignment member.alignment;
  }

(* What the members so far, [other], are with [member] in the same place, as in
   a union. *)
let beside other member =
  {
    size = Z.max other.size member.size;
    alignment = Int.max other.alignment member.alignment;
  }

let in_order members = List.fold ~init:nothing after members |> whole
let in_one_place members = List.fold ~init:nothing beside members |> whole
let slice = in_order [ pointer; pointer ]

let enum_union ~tag payloads =
  in_order [ of_integer tag; in_one_place payloads ]

let array ~length element =
  { element with size = Z.mul element.size (Z.of_int length) }

(* [packing] is the largest alignment that a member can have, as C's
   `#pragma pack` gives it. It is [None] where nothing is packed. With 1, no
   member has padding before it. *)
let packed packing layout =
  let alignment =
    Option.fold ~none:layout.alignment ~some:(Int.min layout.alignment) packing
  in
  { layout with alignment }

(* [known] has the layout of each struct that was asked for, so that one which
   many others have in them is worked out once. *)
let of_type structs =
  let known = ref Body_id.Map.empty in
  let rec of_type : Ty.t -> t = function
    | Integer ty | Enum { underlying = ty; _ } -> of_integer ty
    | Floating ty -> of_floating ty
    | Bool -> bool
    | Pointer _ | Optional _ | Nullptr -> pointer
    | Slice _ -> slice
    | Array { element; length } -> of_type element |> array ~length
    | Struct id | Union id | Enum_union id -> of_known_body id
    (* A case with no payload is [Void]. *)
    | Void | Error | Abstract _ -> nothing
    | Function _ as ty ->
        Format.kasprintf invalid_arg "`%a` has no size" Ty.pp ty
  and of_known_body id =
    match Body_id.Map.find_opt id !known with
    | Some layout -> layout
    | None ->
        let layout = of_body (Body_id.Map.find id structs) in
        known := Body_id.Map.add id layout !known;
        layout
  and of_body : Ty.body -> t = function
    | Members { members; packing } ->
        Iarray.map (member packing) members |> Iarray.to_list |> in_order
    | Alternatives { members; packing } ->
        Iarray.map (member packing) members |> Iarray.to_list |> in_one_place
    | Cases { tag; cases } ->
        Iarray.map (member None) cases |> Iarray.to_list |> enum_union ~tag
  and member packing ({ slot; bits; _ } : Ty.member) =
    let ty =
      Option.fold ~none:slot.ty ~some:(fun (b : Ty.bits) -> b.laid_out_as) bits
    in
    of_type ty |> packed packing
  in
  of_type
