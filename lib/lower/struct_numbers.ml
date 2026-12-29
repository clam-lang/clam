module Body_id = Symbol.Body_id

type t = int Body_id.Map.t

(* The structs of one module that have one name, or that have none. *)
module Alike = Map.Make (struct
  type t = Symbol.Module_id.t * string option

  let compare (a, name) (b, other) =
    match Symbol.Module_id.compare a b with
    | 0 -> Option.compare String.compare name other
    | order -> order
end)

let of_structs structs =
  let add id _ (numbers, counts) =
    let alike = (Body_id.module_id id, Body_id.name id) in
    let number = 1 + (Alike.find_opt alike counts |> Option.value ~default:0) in
    (Body_id.Map.add id number numbers, Alike.add alike number counts)
  in
  let numbers, _ =
    Body_id.Map.fold add structs (Body_id.Map.empty, Alike.empty)
  in
  numbers

let find = Body_id.Map.find
