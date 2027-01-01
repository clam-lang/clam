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

let referent_of_module name : Modules.module_ -> referent = function
  | Plain module_ -> Module { name; module_ }
  | Functor { functor_; _ } -> Functor functor_

type written_in = In_function | In_module | In_module_type

let written_in_by_owner : Symbol.Owner.t -> written_in = function
  | Module_type -> In_module_type
  | In_file _ | Module _ | Parameter _ | Functor _ | Application _ -> In_module

let body_written_in body_id =
  match Symbol.Body_id.position body_id with
  | Written { place = In_function; _ } -> In_function
  | Written { place = Top_level _; _ } | C_declaration _ ->
      written_in_by_owner (Symbol.Body_id.owner body_id)

type site = Declares_here of written_in | Uses_here
type place = { span : Source.Span.t; written_in : written_in }
type name = { span : Source.Span.t; referent : referent; site : site }
type path_looked_up = Modules.entity Modules.looked_up

let note_path (looked_up : path_looked_up) paths =
  match looked_up with
  | { found = Ok None | Error _; modules = []; _ } -> paths
  | { found = Ok (Some _); _ }
  | { found = Ok None | Error _; modules = _ :: _; _ } ->
      looked_up :: paths

let add_module names ((token : Token.t), module_) =
  match Token.name token with
  | Some name ->
      {
        span = token.span;
        referent = referent_of_module name module_;
        site = Uses_here;
      }
      :: names
  | None -> names

(* The names of a path, where [referent_of_last name found] is what its last
   name [name] stands for when the lookup found [found]. *)
let add_looked_up referent_of_last
    ({ found; last; modules } : _ Modules.looked_up) names =
  let names = List.fold_left add_module names modules in
  match (found, last) with
  | Ok (Some found), Some (last : Token.t) -> (
      match Token.name last with
      | Some name ->
          {
            span = last.span;
            referent = referent_of_last name found;
            site = Uses_here;
          }
          :: names
      | None -> names)
  | (Ok _ | Error _), _ -> names

let add_path =
  add_looked_up (fun _ ({ symbol; _ } : Modules.entity) -> Symbol symbol)

(* What the name of a module or a module type does where [Modules] noted it
   with [naming] and [owner]. An alias declares nothing new: it names again what
   is declared above it. *)
let site (naming : Modules.naming) owner =
  match naming with
  | Made_here -> Declares_here (written_in_by_owner owner)
  | Alias -> Uses_here

let add_noted_by_modules (noted : Modules.noted_name) names =
  match noted with
  | Declares { span; symbol } ->
      {
        span;
        referent = Symbol symbol;
        site = Declares_here (written_in_by_owner (Symbol.owner symbol));
      }
      :: names
  | Declares_module { span; name; module_; owner; naming } ->
      {
        span;
        referent = referent_of_module name module_;
        site = site naming owner;
      }
      :: names
  | Declares_module_type { span; name; declares; owner; naming } ->
      {
        span;
        referent = Module_type { name; declares };
        site = site naming owner;
      }
      :: names
  | Refines { span; symbol } ->
      { span; referent = Symbol symbol; site = Uses_here } :: names
  | Module_path looked_up -> add_looked_up referent_of_module looked_up names
  | Module_type_path looked_up ->
      add_looked_up
        (fun name declares -> Module_type { name; declares })
        looked_up names

type declarations = {
  symbols : place list Symbol.Map.t;
  members : place list Member_map.t;
  modules : place list Modules.Module_map.t;
  functors : place list Symbol.Application.Functor_map.t;
  module_types : place list Modules.Module_type_map.t;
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

let add_place place later = place :: Option.value later ~default:[]

(* Goes from the last name to the first, so that the places of each are in the
   order of the text. *)
let add_declaration { span; referent; site } declarations =
  match (site, referent) with
  | Uses_here, _ -> declarations
  | Declares_here written_in, Symbol symbol ->
      {
        declarations with
        symbols =
          Symbol.Map.update symbol
            (fun later -> Some (add_place { span; written_in } later))
            declarations.symbols;
      }
  | Declares_here written_in, Member member ->
      {
        declarations with
        members =
          Member_map.update member
            (fun later -> Some (add_place { span; written_in } later))
            declarations.members;
      }
  | Declares_here written_in, Module { module_; name = _ } ->
      let later = Modules.Module_map.find_opt module_ declarations.modules in
      {
        declarations with
        modules =
          Modules.Module_map.add module_
            (add_place { span; written_in } later)
            declarations.modules;
      }
  | Declares_here written_in, Module_type { declares; name = _ } ->
      let later =
        Modules.Module_type_map.find_opt declares declarations.module_types
      in
      {
        declarations with
        module_types =
          Modules.Module_type_map.add declares
            (add_place { span; written_in } later)
            declarations.module_types;
      }
  | Declares_here written_in, Functor functor_ ->
      let later =
        Symbol.Application.Functor_map.find_opt functor_ declarations.functors
      in
      {
        declarations with
        functors =
          Symbol.Application.Functor_map.add functor_
            (add_place { span; written_in } later)
            declarations.functors;
      }

let of_names names =
  let all = Array.of_list names in
  let kept = sort_without_repeats all in
  let by_start =
    if kept = Array.length all then all else Array.sub all 0 kept
  in
  {
    by_start;
    declarations =
      Array.fold_right add_declaration by_start
        {
          symbols = Symbol.Map.empty;
          members = Member_map.empty;
          modules = Modules.Module_map.empty;
          functors = Symbol.Application.Functor_map.empty;
          module_types = Modules.Module_type_map.empty;
        };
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

let places
    { declarations = { symbols; members; modules; functors; module_types }; _ }
    referent =
  let found =
    match referent with
    | Symbol symbol -> Symbol.Map.find_opt symbol symbols
    | Member member -> Member_map.find_opt member members
    | Module { module_; name = _ } ->
        Modules.Module_map.find_opt module_ modules
    | Module_type { declares; name = _ } ->
        Modules.Module_type_map.find_opt declares module_types
    | Functor functor_ ->
        Symbol.Application.Functor_map.find_opt functor_ functors
  in
  Option.value found ~default:[]
