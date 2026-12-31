module Body_id = Symbol.Body_id

type kind = Struct | Union | Enum_union
type tag = { kind : kind; name : string }
type t = tag Body_id.Map.t

let empty = Body_id.Map.empty

let kind_of : Core.body -> kind = function
  | Struct _ -> Struct
  | Union _ -> Union
  | Enum_union _ -> Enum_union

let numbered name number =
  match (name, number) with
  | Some name, 1 -> name
  | Some name, _ -> Format.asprintf "%d_%s" number name
  | None, _ -> string_of_int number

(* In C, `struct size` and a typedef `struct_size` are two types. *)
let text_of_name id name =
  if
    Symbol.Module_id.equal (Body_id.module_id id) Symbol.Module_id.c
    && not (String.contains name ' ')
  then "typedef_" ^ name
  else C_name.replace_invalid_chars name

let make aggregates =
  let tag kind id number =
    let name = Body_id.name id |> Option.map (text_of_name id) in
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

let find = Body_id.Map.find
