module Module_id = Module_id
module Instance_id = Instance_id
module Body_id = Body_id
module Owner = Owner

type t = { module_ : Module_id.t; owner : Owner.t; index : int; name : string }

let make ?(owner = Owner.File) module_ ~index name =
  { module_; owner; index; name }

let module_ s = s.module_
let owner s = s.owner
let name s = s.name

let compare a b =
  match Module_id.compare a.module_ b.module_ with
  | 0 -> Int.compare a.index b.index
  | order -> order

let equal a b = compare a b = 0
let pp ppf s = Format.fprintf ppf "%s#%d" s.name s.index

module Ordered = struct
  type nonrec t = t

  let compare = compare
end

module Map = Map.Make (Ordered)
module Set = Set.Make (Ordered)
