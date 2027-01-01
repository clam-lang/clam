type member = { body_id : Symbol.Body_id.t; index : int }

module Member_map = Map.Make (struct
  type t = member

  let compare a b =
    match Symbol.Body_id.compare a.body_id b.body_id with
    | 0 -> Int.compare a.index b.index
    | order -> order
end)

type referent =
  | Symbol of Symbol.t
  | Module of { name : string; module_ : Modules.t }
  | Functor of Symbol.Application.functor_
  | Module_type of { name : string; declares : Modules.t }
  | Member of member

let same a b =
  match (a, b) with
  | Symbol a, Symbol b -> Symbol.equal a b
  | Module a, Module b ->
      Modules.same_module (Known (Plain a.module_)) (Known (Plain b.module_))
  | Functor a, Functor b -> Symbol.Application.equal_functors a b
  | Module_type a, Module_type b ->
      Modules.equal_module_types a.declares b.declares
  | Member a, Member b ->
      Symbol.Body_id.equal a.body_id b.body_id && a.index = b.index
  | (Symbol _ | Module _ | Functor _ | Module_type _ | Member _), _ -> false

type site = Declares_here | Uses_here
type name = { span : Source.Span.t; referent : referent; site : site }

let declaring_members member_names =
  Member_map.fold
    (fun member span names ->
      { span; referent = Member member; site = Declares_here } :: names)
    member_names []

type t = {
  by_start : name array;
  member_declarations : Source.Span.t Member_map.t;
}

let starts_before a b = Source.Offset.compare a.span.start b.span.start

let is_sorted names =
  let rec from i =
    i + 1 >= Array.length names
    || (starts_before names.(i) names.(i + 1) <= 0 && from (i + 1))
  in
  from 0

(* Two names at one start are one name, recorded twice, as a check can look at
   an expression twice. *)
let without_repeats names =
  let kept = Dynarray.create () in
  names
  |> Array.iter (fun name ->
      match Dynarray.find_last kept with
      | Some last when starts_before last name = 0 ->
          if not (same last.referent name.referent) then
            invalid_arg
              (Format.asprintf "Named.of_names: two referents at %a"
                 Source.Span.pp name.span)
      | Some _ | None -> Dynarray.add_last kept name);
  Dynarray.to_array kept

let add_declaration declarations { span; referent; site } =
  match (site, referent) with
  | Uses_here, _ -> declarations
  | Declares_here, Member member -> Member_map.add member span declarations
  | Declares_here, (Symbol _ | Module _ | Functor _ | Module_type _) ->
      invalid_arg "Named.of_names: only members are recorded where declared"

let of_names names =
  let names = Array.of_list names in
  if not (is_sorted names) then Array.stable_sort starts_before names;
  let by_start = without_repeats names in
  {
    by_start;
    member_declarations =
      Array.fold_left add_declaration Member_map.empty by_start;
  }

(* The last name that starts at [offset] or before, by a binary search. *)
let last_starting_by { by_start; _ } offset =
  let rec search ~low ~high =
    if low >= high then low
    else
      let middle = (low + high) / 2 in
      if Source.Offset.compare by_start.(middle).span.start offset <= 0 then
        search ~low:(middle + 1) ~high
      else search ~low ~high:middle
  in
  match search ~low:0 ~high:(Array.length by_start) with
  | 0 -> None
  | after -> Some by_start.(after - 1)

let at t offset =
  match last_starting_by t offset with
  | Some name when Source.Offset.compare offset name.span.stop < 0 -> Some name
  | Some _ | None -> None

let member_declaration t member =
  Member_map.find_opt member t.member_declarations
