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

let of_member known member =
  match member with
  | Bits { width = 0; _ } | Padding { width = 0; _ } -> Layout.nothing
  | Whole { ty; _ } | Bits { slot = { ty; _ }; _ } | Padding { ty; _ } ->
      of_type known ty

let members known { body; _ } =
  match body with
  | Struct members | Union members ->
      Iarray.to_list members |> List.map (of_member known)
  | Enum_union { payloads; _ } ->
      Iarray.to_list payloads
      |> List.map (fun ({ ty; _ } : slot) -> of_type known ty)

let of_adt { body; layout; _ } members =
  match (layout, body) with
  | Some layout, _ -> Layout.of_header layout
  | None, Struct _ -> Layout.in_order members
  | None, Union _ -> Layout.in_one_place members
  | None, Enum_union { tag; _ } -> Layout.enum_union ~tag members

let larger (a : Layout.t) (b : Layout.t) = if Z.geq a.size b.size then a else b

let if_too_large ty ~whole ~largest reason =
  if Layout.is_too_large whole && not (Layout.is_too_large largest) then
    [ { ty; reason } ]
  else []

(* The layout of each struct, and the types that are too large. Each type comes
   after those that it has in it by value, so their layouts are there. *)
let lay_out ?also core =
  let add (known, found) : Aggregates.t -> _ = function
    | Declared _ | Incomplete _ | Slice _ -> (known, found)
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
  Aggregates.with_what_is_behind_pointers ?also core
  |> List.fold ~init:(Body_id.Map.empty, []) add

let too_large ?also core =
  let _, found = lay_out ?also core in
  List.rev found

(* The structs that [stmts] pass to a `...`. *)
let rec for_dots stmts = List.concat_map for_dots_in stmts

and for_dots_in { kind; _ } =
  match kind with
  | Call { callee; args; result = _ } ->
      let { params; is_variadic; _ } =
        Core_type.of_operand callee |> Core_type.signature
      in
      if is_variadic then
        List.drop (Iarray.length params) args
        |> List.filter_map (fun arg ->
            match Core_type.of_operand arg with
            | Adt id -> Some id
            | Integer _ | Floating _ | Bool | Void | Pointer _
            | Function_pointer _ | Array _ | Slice _ | Abstract _ ->
                None)
      else []
  | If { then_; else_; condition = _ } -> for_dots then_ @ for_dots else_
  | Loop { body; label = _ } | Labeled (_, body) | Block body -> for_dots body
  | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Break _
  | Switch _ | Fail _ | Return _ ->
      []

(* Few modules pass a struct to a `...`, and to lay out all structs takes time. *)
let zero_for_dots core =
  match
    List.concat_map (fun ({ body; _ } : fn) -> for_dots body) core.functions
  with
  | [] -> []
  | passed ->
      let known, _ = lay_out core in
      Body_id.Set.of_list passed
      |> Body_id.Set.filter (fun id ->
          Z.equal (Body_id.Map.find id known : Layout.t).size Z.zero)
      |> Body_id.Set.elements
      |> List.map (fun id -> Adt id)
