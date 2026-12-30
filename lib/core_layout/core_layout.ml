open Core
module Body_id = Symbol.Body_id

type too_large = { ty : Core.ty; reason : Size_errors.reason }

(* [known] has the layouts of the structs before this one. Nothing else that is
   behind a name can be in a value. *)
let rec of_type known : ty -> Layout.t = function
  | Integer ty -> Layout.of_integer ty
  | Floating ty -> Layout.of_floating ty
  | Bool -> Layout.bool
  | Void -> Layout.nothing
  | Pointer _ | Function_pointer _ -> Layout.pointer
  | Slice _ -> Layout.slice
  | Array { element; length } -> of_type known element |> Layout.array ~length
  | Adt id -> Body_id.Map.find id known
  | Abstract symbol ->
      Format.kasprintf failwith "a value of the abstract type `%a`" Symbol.pp
        symbol

let of_member known packing member =
  let ty =
    match member with
    | Whole { ty; _ } | Bits { slot = { ty; _ }; _ } | Padding { ty; _ } -> ty
  in
  of_type known ty |> Layout.packed packing

let members known { body; packing; _ } =
  match body with
  | Struct members | Union members -> List.map (of_member known packing) members
  | Enum_union { payloads; _ } ->
      List.map (fun ({ ty; _ } : slot) -> of_type known ty) payloads

let of_adt { body; _ } members =
  match body with
  | Struct _ -> Layout.in_order members
  | Union _ -> Layout.in_one_place members
  | Enum_union { tag; _ } -> Layout.enum_union ~tag members

let larger (a : Layout.t) (b : Layout.t) = if Z.geq a.size b.size then a else b

let if_too_large ty ~whole ~largest reason =
  if Layout.is_too_large whole && not (Layout.is_too_large largest) then
    [ { ty; reason } ]
  else []

(* Each type comes after those that it has in it by value, so their layouts are
   there. *)
let too_large ?also core =
  let add (known, found) : Aggregates.t -> _ = function
    | Incomplete _ | Slice _ -> (known, found)
    | Array { element; length } ->
        let ty = Array { element; length } in
        let largest = of_type known element in
        let whole = Layout.array ~length largest in
        (known, if_too_large ty ~whole ~largest (Elements largest) @ found)
    | Adt ({ id; _ } as adt) ->
        let members = members known adt in
        let largest = List.fold ~init:Layout.nothing larger members in
        let whole = of_adt adt members in
        ( Body_id.Map.add id whole known,
          if_too_large (Adt id) ~whole ~largest (Members largest) @ found )
  in
  let _, found =
    Aggregates.in_definition_order ?also core
    |> List.fold ~init:(Body_id.Map.empty, []) add
  in
  List.rev found
