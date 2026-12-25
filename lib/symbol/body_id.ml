type origin = Interface | Implementation

type t = {
  module_ : Module_id.t;
  origin : origin;
  start : int;
  name : string option;
}

let make module_ origin ~start ~name = { module_; origin; start; name }
let module_ t = t.module_
let origin t = t.origin
let start t = t.start
let name t = t.name
let origin_rank = function Interface -> 0 | Implementation -> 1

let compare a b =
  match Module_id.compare a.module_ b.module_ with
  | 0 -> (
      match Int.compare (origin_rank a.origin) (origin_rank b.origin) with
      | 0 -> Int.compare a.start b.start
      | order -> order)
  | order -> order

let equal a b = compare a b = 0

module Ordered = struct
  type nonrec t = t

  let compare = compare
end

module Map = Map.Make (Ordered)
module Set = Set.Make (Ordered)
