type t = { module_ : Module_id.t; index : int }

let make module_ ~index = { module_; index }
let module_ t = t.module_

let compare a b =
  match Module_id.compare a.module_ b.module_ with
  | 0 -> Int.compare a.index b.index
  | order -> order

let equal a b = compare a b = 0
