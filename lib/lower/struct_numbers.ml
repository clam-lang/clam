module Body_id = Symbol.Body_id

type t = int Body_id.Map.t

(* The structs of one module that have one name, or that have none. Those of an `s`
   in the file, as after `module s : Shape = shape;`, are counted by themselves:
   whoever includes the file may not know of `s`. *)
module Alike = Map.Make (struct
  type t = Symbol.Module_id.t * string list * string option

  let compare (a, path, name) (b, other_path, other) =
    match Symbol.Module_id.compare a b with
    | 0 -> (
        match List.compare String.compare path other_path with
        | 0 -> Option.compare String.compare name other
        | order -> order)
    | order -> order
end)

let of_structs structs =
  let add id _ (numbers, counts) =
    let path = Symbol.Owner.path (Body_id.owner id) in
    let alike = (Body_id.module_id id, path, Body_id.name id) in
    let number = 1 + (Alike.find_opt alike counts |> Option.value ~default:0) in
    (Body_id.Map.add id number numbers, Alike.add alike number counts)
  in
  let numbers, _ =
    Body_id.Map.fold add structs (Body_id.Map.empty, Alike.empty)
  in
  numbers

let find = Body_id.Map.find
