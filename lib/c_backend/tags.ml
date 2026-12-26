module Body_id = Symbol.Body_id

type t = string Body_id.Map.t

let empty = Body_id.Map.empty

(* The structs of one module that have one name, or that have none. *)
module Alike = Map.Make (struct
  type t = Symbol.Module_id.t * string option

  let compare (a, name) (b, other) =
    match Symbol.Module_id.compare a b with
    | 0 -> Option.compare String.compare name other
    | order -> order
end)

let id_of : Aggregates.t -> Body_id.t option = function
  | Struct { id; _ } | Incomplete (Core.Struct id) -> Some id
  | Incomplete _ | Array _ | Slice _ -> None

let tag name number =
  match (name, number) with
  | Some name, 1 -> name
  | Some name, _ -> Format.asprintf "%d_%s" number name
  | None, _ -> string_of_int number

let of_aggregates aggregates =
  let add id (tags, counts) =
    let name = Body_id.name id |> Option.map C_name.part in
    let alike = (Body_id.module_ id, name) in
    let number = 1 + (Alike.find_opt alike counts |> Option.value ~default:0) in
    (Body_id.Map.add id (tag name number) tags, Alike.add alike number counts)
  in
  let ids = List.filter_map id_of aggregates |> Body_id.Set.of_list in
  let tags, _ = Body_id.Set.fold add ids (empty, Alike.empty) in
  tags

let find = Body_id.Map.find
