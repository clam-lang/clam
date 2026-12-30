module Ordered = struct
  type t =
    | Written of { module_id : Module_id.t; index : int }
    | In_application of { made : t; in_body : t }

  (* The modules in one module share the id of that one, so most of a long path
     is the same value. *)
  let rec compare a b = if a == b then 0 else compare_parts a b

  and compare_parts a b =
    match (a, b) with
    | Written a, Written b -> (
        match Module_id.compare a.module_id b.module_id with
        | 0 -> Int.compare a.index b.index
        | order -> order)
    | In_application a, In_application b -> (
        match compare a.made b.made with
        | 0 -> compare a.in_body b.in_body
        | order -> order)
    | Written _, In_application _ -> -1
    | In_application _, Written _ -> 1
end

include Ordered

let make module_id ~index = Written { module_id; index }

let rec in_application ~made = function
  | Written _ as in_body -> In_application { made; in_body }
  | In_application { made = inside; in_body } ->
      In_application { made = in_application ~made inside; in_body }

type in_application = { made : t; in_body : t }

let application_that_made = function
  | Written _ -> None
  | In_application { made; in_body } -> Some { made; in_body }

let rec module_id = function
  | Written { module_id; _ } -> module_id
  | In_application { made; _ } -> module_id made

let equal a b = compare a b = 0

module Set = Set.Make (Ordered)
module Map = Map.Make (Ordered)
