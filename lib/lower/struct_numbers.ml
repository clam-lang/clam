module Body_id = Symbol.Body_id

type t = int Body_id.Map.t

(* The structs of one module that have one name, or that have none. Those of an `s`
   in the file, as after `module s : Shape = shape;`, are counted by themselves:
   whoever includes the file may not know of `s`. So are those of each application
   of a functor. *)
type alike = {
  module_id : Symbol.Module_id.t;
  application : Symbol.Application.t option;
  path : string list;
  name : string option;
}

module Alike = Map.Make (struct
  type t = alike

  let compare a b =
    match Symbol.Module_id.compare a.module_id b.module_id with
    | 0 -> (
        match
          Option.compare Symbol.Application.compare a.application b.application
        with
        | 0 -> (
            match List.compare String.compare a.path b.path with
            | 0 -> Option.compare String.compare a.name b.name
            | order -> order)
        | order -> order)
    | order -> order
end)

(* The path without the application in it, which [alike] has already. As text it
   could be very long: `f(down, down)` has the application that made `down` in it
   twice, and that has the one around it in it twice. *)
let names_in_path owner =
  Symbol.Owner.segments owner
  |> List.filter_map (function
    | Symbol.Application.Name name -> Some name
    | Applied _ -> None)

let of_structs structs =
  let add id _ (numbers, counts) =
    let alike =
      {
        module_id = Body_id.module_id id;
        application = Body_id.application id;
        path = names_in_path (Body_id.owner id);
        name = Body_id.name id;
      }
    in
    let number = 1 + (Alike.find_opt alike counts |> Option.value ~default:0) in
    (Body_id.Map.add id number numbers, Alike.add alike number counts)
  in
  let numbers, _ =
    Body_id.Map.fold add structs (Body_id.Map.empty, Alike.empty)
  in
  numbers

let find = Body_id.Map.find
