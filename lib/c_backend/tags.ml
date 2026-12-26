module Body_id = Symbol.Body_id

type keyword = Struct | Union
type tag = { keyword : keyword; name : string }
type t = tag Body_id.Map.t

let empty = Body_id.Map.empty

(* The structs of one module that have one name, or that have none. *)
module Alike = Map.Make (struct
  type t = Symbol.Module_id.t * string option

  let compare (a, name) (b, other) =
    match Symbol.Module_id.compare a b with
    | 0 -> Option.compare String.compare name other
    | order -> order
end)

let keyword_of : Core.body -> keyword = function
  | Struct _ | Enum_union _ -> Struct
  | Union _ -> Union

let adt_of : Aggregates.t -> (Body_id.t * keyword) option = function
  | Adt { id; body; _ } -> Some (id, keyword_of body)
  | Incomplete (Core.Adt id) -> Some (id, Struct)
  | Incomplete _ | Array _ | Slice _ -> None

let numbered name number =
  match (name, number) with
  | Some name, 1 -> name
  | Some name, _ -> Format.asprintf "%d_%s" number name
  | None, _ -> string_of_int number

let of_aggregates aggregates =
  let add id keyword (tags, counts) =
    let name = Body_id.name id |> Option.map C_name.part in
    let alike = (Body_id.module_ id, name) in
    let number = 1 + (Alike.find_opt alike counts |> Option.value ~default:0) in
    let tag = { keyword; name = numbered name number } in
    (Body_id.Map.add id tag tags, Alike.add alike number counts)
  in
  let adts =
    List.filter_map adt_of aggregates |> List.to_seq |> Body_id.Map.of_seq
  in
  let tags, _ = Body_id.Map.fold add adts (empty, Alike.empty) in
  tags

let find = Body_id.Map.find
