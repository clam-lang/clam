module Body_id = Symbol.Body_id

type kind = Struct | Union | Enum_union
type tag = { kind : kind; name : string }

type t = {
  aggregates : tag Body_id.Map.t;
  externs : Core.import list String.Map.t;  (** each once, the first one first *)
}

let empty = { aggregates = Body_id.Map.empty; externs = String.Map.empty }

(* The structs of one module that have one name, or that have none. *)
module Alike = Map.Make (struct
  type t = Symbol.Module_id.t * string option

  let compare (a, name) (b, other) =
    match Symbol.Module_id.compare a b with
    | 0 -> Option.compare String.compare name other
    | order -> order
end)

let kind_of : Core.body -> kind = function
  | Struct _ -> Struct
  | Union _ -> Union
  | Enum_union _ -> Enum_union

let adt_of : Aggregates.t -> (Body_id.t * kind) option = function
  | Adt { id; body; _ } -> Some (id, kind_of body)
  | Incomplete (Core.Adt id) -> Some (id, Struct)
  | Incomplete _ | Array _ | Slice _ -> None

let numbered name number =
  match (name, number) with
  | Some name, 1 -> name
  | Some name, _ -> Format.asprintf "%d_%s" number name
  | None, _ -> string_of_int number

(* The aggregates are in the order that C needs, which depends on where they are
   used. So they are put in a map, and counted in the order of their ids. *)
let of_aggregates aggregates =
  let add id kind (tags, counts) =
    let name = Body_id.name id |> Option.map C_name.replace_invalid_chars in
    let alike = (Body_id.module_id id, name) in
    let number = 1 + (Alike.find_opt alike counts |> Option.value ~default:0) in
    let tag = { kind; name = numbered name number } in
    (Body_id.Map.add id tag tags, Alike.add alike number counts)
  in
  let adts =
    List.filter_map adt_of aggregates |> List.to_seq |> Body_id.Map.of_seq
  in
  let tags, _ = Body_id.Map.fold add adts (Body_id.Map.empty, Alike.empty) in
  tags

let externs_of imports =
  let add externs (import : Core.import) =
    match import with
    | Import_function (C_symbol name, _) | Import_variable (C_symbol name, _) ->
        let others =
          String.Map.find_opt name externs |> Option.value ~default:[]
        in
        if List.exists (( = ) import) others then externs
        else String.Map.add name (others @ [ import ]) externs
    | Import_function _ | Import_variable _ -> externs
  in
  List.fold ~init:String.Map.empty add imports

let make aggregates ~imports =
  { aggregates = of_aggregates aggregates; externs = externs_of imports }

let find id { aggregates; _ } = Body_id.Map.find id aggregates

let extern_name name import { externs; _ } =
  match String.Map.find name externs |> List.find_index (( = ) import) with
  | Some index -> numbered (Some name) (index + 1)
  | None -> failwith "a C symbol that is not imported with this type"
