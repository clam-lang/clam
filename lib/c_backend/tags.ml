module Body_id = Symbol.Body_id

type kind = Of_clam of Core.adt_kind | Of_header of C_include.struct_
type tag = { kind : kind; name : string }

type t = {
  tags : tag Body_id.Map.t;
  without_assignment : Body_id.Set.t;
  with_volatile : Body_id.Set.t;
  hidden_macros : string list;
  arguments_as : string option list String.Map.t;
  long_texts : Long_texts.t;
}

let empty =
  {
    tags = Body_id.Map.empty;
    without_assignment = Body_id.Set.empty;
    with_volatile = Body_id.Set.empty;
    hidden_macros = [];
    arguments_as = String.Map.empty;
    long_texts = Long_texts.empty;
  }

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

let tags_of ~struct_of_header aggregates =
  let tag kind id number =
    match struct_of_header id with
    | Some struct_ ->
        let name =
          Option.fold struct_.C_include.written ~none:"anonymous"
            ~some:(name_of_header_struct id)
        in
        Some (id, { kind = Of_header struct_; name })
    | None ->
        let name = Body_id.name id |> Option.map C_name.replace_invalid_chars in
        Some (id, { kind = Of_clam kind; name = numbered name number })
  in
  let tag_of : Aggregates.t -> (Body_id.t * tag) option = function
    | Adt adt ->
        let ({ id; number; adt_kind } : Core.declaration) =
          Core_type.declaration_of adt
        in
        tag adt_kind id number
    | Declared { id; number; adt_kind } -> tag adt_kind id number
    | Incomplete (Core.Adt id) -> tag A_struct id 1
    | Incomplete _ | Array _ | Slice _ | Aligned _ -> None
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
        let leads_there ({ ty; access; alignment = _ } : Core.slot) =
          is_wanted id access || is_among found ty
        in
        if List.exists leads_there (Core_type.slots_of body) then
          Body_id.Set.add id found
        else found
    | Declared _ | Incomplete _ | Array _ | Slice _ | Aligned _ -> found
  in
  List.fold ~init:Body_id.Set.empty add aggregates

let is_const_in_c tags id ({ constness; _ } : Qualifier.access) =
  match (Body_id.Map.find id tags).kind with
  | Of_header _ -> constness = Const
  | Of_clam _ -> false

let is_volatile _ ({ volatility; _ } : Qualifier.access) = volatility = Volatile

(* The words in the C of a type: `typeof`, `struct`, `shape` and `corner`. *)
let words_in text =
  String.map
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c | _ -> ' ')
    text
  |> String.split_on_char ' '

let macros_among macros ~enums tags =
  let names { kind; _ } =
    match kind with
    | Of_clam _ -> []
    | Of_header { written; members } ->
        List.filter_map Fun.id members
        @ Option.fold written ~none:[] ~some:words_in
  in
  Body_id.Map.bindings tags
  |> List.concat_map (fun (_, tag) -> names tag)
  |> List.append
       (List.concat_map
          (fun ({ written; _ } : C_include.enum) -> words_in written)
          enums)
  |> String.Set.of_list |> String.Set.inter macros |> String.Set.elements

let arguments_of_functions headers =
  List.filter_map
    (fun ({ use; extended_float; _ } : C_include.entity) ->
      match (use, extended_float) with
      | Value name, Some { arguments_as; _ } -> Some (name, arguments_as)
      | Value _, None | Type _, _ -> None)
    headers
  |> String.Map.of_list

let make ~struct_of_header ~enums ~headers ~macros ~long_texts aggregates =
  let tags = tags_of ~struct_of_header aggregates in
  {
    tags;
    hidden_macros = macros_among macros ~enums tags;
    without_assignment = with_member (is_const_in_c tags) aggregates;
    with_volatile = with_member is_volatile aggregates;
    arguments_as = arguments_of_functions headers;
    long_texts;
  }

let hidden_macros t = t.hidden_macros
let find id { tags; _ } = Body_id.Map.find id tags
let is_assignable ty t = not (is_among t.without_assignment ty)
let long_text text { long_texts; _ } = Long_texts.name text long_texts

let arguments_as name { arguments_as; _ } =
  String.Map.find_opt name arguments_as |> Option.value ~default:[]

let has_volatile_member ty t = is_among t.with_volatile ty
