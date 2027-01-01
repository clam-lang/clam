open Core
module Body_id = Symbol.Body_id

type too_large = { ty : Core.ty; reason : Size_errors.reason }

(* [of_adt] is asked for the layout of each struct. Nothing else that is behind a
   name can be in a value. *)
let rec of_type_with of_adt : ty -> Layout.t = function
  | Integer ty -> Layout.of_integer ty
  | Floating ty -> Layout.of_floating ty
  | Bool -> Layout.bool
  | Void -> Layout.nothing
  | Pointer _ | Function_pointer _ -> Layout.pointer
  | Slice _ -> Layout.slice
  | Array { element; length } ->
      of_type_with of_adt element |> Layout.array ~length
  | Adt id -> of_adt id
  | Abstract symbol ->
      Format.kasprintf failwith "a value of the abstract type `%a`" Symbol.pp
        symbol

let of_slot of_adt ({ ty; alignment; _ } : slot) =
  of_type_with of_adt ty |> Layout.with_alignment alignment

let of_member of_adt member =
  match member with
  | Bits { width = 0; _ } | Padding { width = 0; _ } -> Layout.nothing
  | Whole slot -> of_slot of_adt slot
  | Bits { slot = { ty; _ }; _ } | Padding { ty; _ } -> of_type_with of_adt ty

let members_with of_adt { body; _ } =
  match body with
  | Struct members | Union members ->
      Iarray.to_list members |> List.map (of_member of_adt)
  | Enum_union { payloads; _ } ->
      Iarray.to_list payloads |> List.map (of_slot of_adt)

let of_adt { body; layout; _ } members =
  match (layout, body) with
  | Some layout, _ -> Layout.of_header layout
  | None, Struct _ -> Layout.in_order members
  | None, Union _ -> Layout.in_one_place members
  | None, Enum_union { tag; _ } -> Layout.enum_union ~tag members

(* [known] has the layouts of the structs before this one. *)
let in_known known id = Body_id.Map.find id known
let members known = members_with (in_known known)
let of_known known = of_type_with (in_known known)

let rec of_type adts =
  of_type_with (fun id ->
      let adt = Body_id.Map.find id adts in
      members_with (fun id -> of_type adts (Adt id)) adt |> of_adt adt)

type size = Exactly of Layout.t | At_most of Layout.t

(* C puts bit-fields together, and [of_member] gives each a unit of its own. *)
let is_exact found ({ body; layout; _ } : adt) =
  let rec of_type : ty -> bool = function
    | Array { element; _ } -> of_type element
    | Adt id -> (
        match Body_id.Map.find id found with
        | Exactly _ -> true
        | At_most _ -> false)
    | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
    | Slice _ | Abstract _ ->
        true
  in
  let of_member = function
    | Whole { ty; _ } -> of_type ty
    | Bits _ | Padding _ -> false
  in
  Option.is_some layout
  ||
  match body with
  | Struct members | Union members -> Iarray.for_all of_member members
  | Enum_union { payloads; _ } ->
      Iarray.for_all (fun ({ ty; _ } : slot) -> of_type ty) payloads

let sizes aggregates =
  let add (known, found) : Aggregates.t -> _ = function
    | Declared _ | Incomplete _ | Slice _ | Array _ | Aligned _ -> (known, found)
    | Adt ({ id; _ } as adt) ->
        let layout = of_adt adt (members known adt) in
        let size =
          if is_exact found adt then Exactly layout else At_most layout
        in
        (Body_id.Map.add id layout known, Body_id.Map.add id size found)
  in
  let _, found =
    List.fold ~init:(Body_id.Map.empty, Body_id.Map.empty) add aggregates
  in
  found

let larger (a : Layout.t) (b : Layout.t) = if Z.geq a.size b.size then a else b

let if_too_large ty ~whole ~largest reason =
  if Layout.is_too_large whole && not (Layout.is_too_large largest) then
    [ { ty; reason } ]
  else []

(* The layout of each struct, and the types that are too large. Each type comes
   after those that it has in it by value, so their layouts are there. *)
let lay_out ?also core =
  let add (known, found) : Aggregates.t -> _ = function
    | Declared _ | Incomplete _ | Slice _ | Aligned _ -> (known, found)
    | Array { element; length } ->
        let ty = Array { element; length } in
        let largest = of_known known element in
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
