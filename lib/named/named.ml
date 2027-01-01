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

type declarations = {
  symbols : Source.Span.t Symbol.Map.t;
  members : Source.Span.t Member_map.t;
}

type t = { by_start : name array; declarations : declarations }

let starts_before a b = Source.Offset.compare a.span.start b.span.start

(* Sorts [names] and drops the repeats in place, and gives how many are kept.
   Two names at one start are one name, recorded twice, as a check can look at
   an expression twice. *)
let sort_without_repeats names =
  Array.stable_sort starts_before names;
  let kept = ref 0 in
  names
  |> Array.iter (fun name ->
      if !kept > 0 && starts_before names.(!kept - 1) name = 0 then (
        if not (same names.(!kept - 1).referent name.referent) then
          invalid_arg
            (Format.asprintf "Named.of_names: two referents at %a"
               Source.Span.pp name.span))
      else (
        names.(!kept) <- name;
        incr kept));
  !kept

let add_declaration declarations { span; referent; site } =
  match (site, referent) with
  | Uses_here, _ -> declarations
  | Declares_here, Symbol symbol ->
      {
        declarations with
        symbols = Symbol.Map.add symbol span declarations.symbols;
      }
  | Declares_here, Member member ->
      {
        declarations with
        members = Member_map.add member span declarations.members;
      }
  | Declares_here, (Module _ | Functor _ | Module_type _) ->
      invalid_arg
        "Named.of_names: only symbols and members are recorded where declared"

let of_names names =
  let all = Array.of_list names in
  let kept = sort_without_repeats all in
  let by_start =
    if kept = Array.length all then all else Array.sub all 0 kept
  in
  {
    by_start;
    declarations =
      Array.fold_left add_declaration
        { symbols = Symbol.Map.empty; members = Member_map.empty }
        by_start;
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

let declaration { declarations = { symbols; members }; _ } = function
  | Symbol symbol -> Symbol.Map.find_opt symbol symbols
  | Member member -> Member_map.find_opt member members
  | Module _ | Functor _ | Module_type _ -> None
