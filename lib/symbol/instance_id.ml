module Ordered = struct
  type t =
    | Written of { module_id : Module_id.t; index : int }
    | In_application of { made : t; in_body : t }

  (* The modules in one module share the id of that one, so most of a long path
     is the same value. But two paths of different lengths have it at different
     depths, as here, where `a` is a `f2(int_ord)` and each functor has the one
     before it as `below`:

       a::below           made: a             in_body: the `below` of `f2`
       a::below::below    made: a::below      in_body: the `below` of `f1`

     To compare what [made] them goes down to the end of the shorter path. So
     [in_body] comes first, which differs here and is only one step. *)
  let rec compare a b = if a == b then 0 else compare_parts a b

  and compare_parts a b =
    match (a, b) with
    | Written a, Written b -> (
        match Module_id.compare a.module_id b.module_id with
        | 0 -> Int.compare a.index b.index
        | order -> order)
    | In_application a, In_application b -> (
        match compare a.in_body b.in_body with
        | 0 -> compare a.made b.made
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

let rec index = function
  | Written { index; _ } -> index
  | In_application { in_body; _ } -> index in_body

let equal a b = compare a b = 0

module Set = Set.Make (Ordered)
module Map = Map.Make (Ordered)
