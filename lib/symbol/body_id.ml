type origin = Origin.t = Interface | Implementation
type place = Top_level of origin | In_function

type t = {
  module_id : Module_id.t;
  place : place;
  start : Source.Offset.t;
  name : string option;
  instance : Instance_id.t option;
  owner : Owner.t;
  header : Header_id.t option;
}

let make ?(owner = Owner.In_file []) ?header module_id place ~start ~name =
  { module_id; place; start; name; instance = None; owner; header }

let instantiate t instance ~owner =
  {
    t with
    module_id = Instance_id.module_id instance;
    instance = Some instance;
    owner;
  }

let apply t application = { t with owner = Owner.apply t.owner application }
let application t = Owner.application t.owner

let unapply t =
  Owner.unapply t.owner
  |> Option.map (fun (application, owner) -> (application, { t with owner }))

let module_id t = t.module_id
let place t = t.place
let owner t = t.owner
let instance t = t.instance
let start t = t.start

let file t =
  match t.header with
  | Some header -> Named_file.Header header
  | None -> Module t.module_id

let name t = t.name

let place_rank = function
  | Top_level Interface -> 0
  | Top_level Implementation -> 1
  | In_function -> 2

let compare a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> (
      match Int.compare (place_rank a.place) (place_rank b.place) with
      | 0 -> (
          match Source.Offset.compare a.start b.start with
          | 0 -> (
              match
                Option.compare Instance_id.compare a.instance b.instance
              with
              | 0 ->
                  Option.compare Application.compare (application a)
                    (application b)
              | order -> order)
          | order -> order)
      | order -> order)
  | order -> order

let equal a b = compare a b = 0

module Ordered = struct
  type nonrec t = t

  let compare = compare
end

module Map = Map.Make (Ordered)
module Set = Set.Make (Ordered)
