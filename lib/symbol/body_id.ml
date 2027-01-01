type origin = Origin.t = Interface | Implementation
type place = Top_level of origin | In_function of origin
type written = { place : place; start : Source.Offset.t }
type position = Written of written | C_declaration of C_key.record

type t = {
  module_id : Module_id.t;
  position : position;
  name : string option;
  instance : Instance_id.t option;
  owner : Owner.t;
  header : Header_id.t option;
}

let make ?(owner = Owner.In_file []) ?header module_id place ~start ~name =
  {
    module_id;
    position = Written { place; start };
    name;
    instance = None;
    owner;
    header;
  }

let of_c ?header record ~name =
  {
    module_id = Module_id.c;
    position = C_declaration record;
    name;
    instance = None;
    owner = In_file [];
    header;
  }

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
let owner t = t.owner
let instance t = t.instance
let position t = t.position

let file t =
  match t.header with
  | Some header -> Named_file.Header header
  | None -> Module t.module_id

let name t = t.name

let compare_place a b =
  match (a, b) with
  | Top_level a, Top_level b | In_function a, In_function b ->
      Origin.compare a b
  | Top_level _, In_function _ -> -1
  | In_function _, Top_level _ -> 1

let compare_position a b =
  match (a, b) with
  | Written a, Written b -> (
      match compare_place a.place b.place with
      | 0 -> Source.Offset.compare a.start b.start
      | order -> order)
  | C_declaration a, C_declaration b -> C_key.compare_record a b
  | Written _, C_declaration _ -> -1
  | C_declaration _, Written _ -> 1

let compare a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> (
      match compare_position a.position b.position with
      | 0 -> (
          match Option.compare Instance_id.compare a.instance b.instance with
          | 0 ->
              Option.compare Application.compare (application a) (application b)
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
