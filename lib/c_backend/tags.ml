module Body_id = Symbol.Body_id

type kind = Struct | Union | Enum_union | Of_header of C_include.struct_
type tag = { kind : kind; name : string }

type t = {
  tags : tag Body_id.Map.t;
  without_assignment : Body_id.Set.t;
  with_volatile : Body_id.Set.t;
  hidden_macros : string list;
}

let empty =
  {
    tags = Body_id.Map.empty;
    without_assignment = Body_id.Set.empty;
    with_volatile = Body_id.Set.empty;
    hidden_macros = [];
  }

let kind_of : Core.body -> kind = function
  | Struct _ -> Struct
  | Union _ -> Union
  | Enum_union _ -> Enum_union

let numbered name number =
  match (name, number) with
  | Some name, 1 -> name
  | Some name, _ -> Format.asprintf "%d_%s" number name
  | None, _ -> string_of_int number

(* In C, `struct size` and a typedef `struct_size` are two types. Two headers can
   each have a typedef `Item`, so that has a hash of the header and of how the type
   is written. *)
let name_of_header_struct id written =
  match Body_id.name id with
  | Some name when String.contains name ' ' -> C_name.replace_invalid_chars name
  | name ->
      let file = Symbol.Named_file.text (Body_id.file id) in
      Format.asprintf "%s_%a"
        (Option.fold name ~none:"unnamed" ~some:(fun name -> "typedef_" ^ name))
        C_name.pp_hash
        (Format.asprintf "%s %s" file written)

let tags_of ~header_structs aggregates =
  let tag kind id number =
    match Body_id.Map.find_opt id header_structs with
    | Some struct_ ->
        let name =
          Option.fold struct_.C_include.written ~none:"anonymous"
            ~some:(name_of_header_struct id)
        in
        Some (id, { kind = Of_header struct_; name })
    | None ->
        let name = Body_id.name id |> Option.map C_name.replace_invalid_chars in
        Some (id, { kind; name = numbered name number })
  in
  let tag_of : Aggregates.t -> (Body_id.t * tag) option = function
    | Adt { id; body; number; packing = _ }
    | Declared { id; body; number; packing = _ } ->
        tag (kind_of body) id number
    | Incomplete (Core.Adt id) -> tag Struct id 1
    | Incomplete _ | Array _ | Slice _ -> None
  in
  List.filter_map tag_of aggregates |> List.to_seq |> Body_id.Map.of_seq

let rec is_among found : Core.ty -> bool = function
  | Adt id -> Body_id.Set.mem id found
  | Array { element; _ } -> is_among found element
  | Integer _ | Floating _ | Bool | Void | Pointer _ | Function_pointer _
  | Abstract _ | Slice _ ->
      false

(* The structs that have a member for which [is_wanted] is true, or that have such a
   struct in them. Each struct comes after those that it has in it. *)
let with_member is_wanted aggregates =
  let add found : Aggregates.t -> Body_id.Set.t = function
    | Adt { id; body; _ } ->
        let leads_there ({ ty; access } : Core.slot) =
          is_wanted id access || is_among found ty
        in
        if List.exists leads_there (Core_type.slots_of body) then
          Body_id.Set.add id found
        else found
    | Declared _ | Incomplete _ | Array _ | Slice _ -> found
  in
  List.fold ~init:Body_id.Set.empty add aggregates

let is_const_in_c ~header_structs id ({ constness; _ } : Qualifier.access) =
  constness = Const && Body_id.Map.mem id header_structs

let is_volatile _ ({ volatility; _ } : Qualifier.access) = volatility = Volatile

(* The words in the C of a type: `typeof`, `struct`, `shape` and `corner`. *)
let words_in text =
  String.map
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c | _ -> ' ')
    text
  |> String.split_on_char ' '

let macros_among macros tags =
  let names { kind; _ } =
    match kind with
    | Struct | Union | Enum_union -> []
    | Of_header { written; members } ->
        List.filter_map Fun.id members
        @ Option.fold written ~none:[] ~some:words_in
  in
  Body_id.Map.bindings tags
  |> List.concat_map (fun (_, tag) -> names tag)
  |> String.Set.of_list |> String.Set.inter macros |> String.Set.elements

let make ~header_structs ~macros aggregates =
  let tags = tags_of ~header_structs aggregates in
  {
    tags;
    hidden_macros = macros_among macros tags;
    without_assignment = with_member (is_const_in_c ~header_structs) aggregates;
    with_volatile = with_member is_volatile aggregates;
  }

let hidden_macros t = t.hidden_macros
let find id { tags; _ } = Body_id.Map.find id tags
let is_assignable ty t = not (is_among t.without_assignment ty)
let has_volatile_member ty t = is_among t.with_volatile ty
