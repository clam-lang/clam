type t = { module_id : Module_id.t; index : int }

let make module_id ~index = { module_id; index }
let module_id t = t.module_id

let compare a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> Int.compare a.index b.index
  | order -> order

let equal a b = compare a b = 0
