module Module_id = Module_id
module Instance_id = Instance_id
module Body_id = Body_id
module Owner = Owner
module Header_id = Header_id
module Named_file = Named_file
module Application = Application
module C_key = C_key

type local =
  | Index of int
  | In_function of { origin : Origin.t; index : int }
  | C_declaration of C_key.t

type t = {
  module_id : Module_id.t;
  owner : Owner.t;
  local : local;
  name : string;
  instance : Instance_id.t option;
  included_by : Module_id.t option;
}

let make ?(owner = Owner.In_file []) module_id ~index name =
  {
    module_id;
    owner;
    local = Index index;
    name;
    instance = None;
    included_by = None;
  }

let in_function module_id origin ~index name =
  {
    module_id;
    owner = In_file [];
    local = In_function { origin; index };
    name;
    instance = None;
    included_by = None;
  }

let of_c key name =
  {
    module_id = Module_id.c;
    owner = In_file [];
    local = C_declaration key;
    name;
    instance = None;
    included_by = None;
  }

let instantiate s instance ~owner =
  {
    s with
    module_id = Instance_id.module_id instance;
    instance = Some instance;
    owner;
  }

let module_id s = s.module_id
let owner s = s.owner

let index s =
  match s.local with
  | Index index | In_function { origin = _; index } -> Some index
  | C_declaration _ -> None

let included_by s = s.included_by
let include_by s module_id = { s with included_by = Some module_id }
let name s = s.name
let application s = Owner.application s.owner
let apply s application = { s with owner = Owner.apply s.owner application }

let unapply s =
  Owner.unapply s.owner
  |> Option.map (fun (application, owner) -> (application, { s with owner }))

let compare_local a b =
  match (a, b) with
  | Index a, Index b -> Int.compare a b
  | In_function a, In_function b -> (
      match Origin.compare a.origin b.origin with
      | 0 -> Int.compare a.index b.index
      | order -> order)
  | C_declaration a, C_declaration b -> C_key.compare a b
  | Index _, (In_function _ | C_declaration _) -> -1
  | In_function _, C_declaration _ -> -1
  | In_function _, Index _ -> 1
  | C_declaration _, (Index _ | In_function _) -> 1

let compare a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> (
      match compare_local a.local b.local with
      | 0 -> (
          match Option.compare Instance_id.compare a.instance b.instance with
          | 0 ->
              Option.compare Application.compare
                (Owner.application a.owner)
                (Owner.application b.owner)
          | order -> order)
      | order -> order)
  | order -> order

let equal a b = compare a b = 0

let pp ppf s =
  match s.local with
  | Index index | In_function { origin = _; index } ->
      Format.fprintf ppf "%s#%d" s.name index
  | C_declaration _ -> Format.pp_print_string ppf s.name

module Supply = struct
  type t = { module_id : Module_id.t; mutable next_index : int }

  let create module_id ~next_index = { module_id; next_index }

  let make t name =
    let index = t.next_index in
    t.next_index <- index + 1;
    make t.module_id ~index name
end

module Ordered = struct
  type nonrec t = t

  let compare = compare
end

module Map = Map.Make (Ordered)
module Set = Set.Make (Ordered)
