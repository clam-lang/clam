type origin = Interface | Implementation

type t = {
  module_id : Module_id.t;
  origin : origin;
  start : int;
  name : string option;
  instance : Instance_id.t option;
  owner : Owner.t;
}

let make ?(owner = Owner.File) module_id origin ~start ~name =
  { module_id; origin; start; name; instance = None; owner }

let instantiate t instance ~owner =
  {
    t with
    module_id = Instance_id.module_id instance;
    instance = Some instance;
    owner;
  }

let module_id t = t.module_id
let origin t = t.origin
let owner t = t.owner
let instance t = t.instance
let start t = t.start
let name t = t.name
let origin_rank = function Interface -> 0 | Implementation -> 1

let compare a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> (
      match Int.compare (origin_rank a.origin) (origin_rank b.origin) with
      | 0 -> (
          match Int.compare a.start b.start with
          | 0 -> Option.compare Instance_id.compare a.instance b.instance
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
