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

module Referent_map = struct
  type 'a t = {
    symbols : 'a Symbol.Map.t;
    members : 'a Member_map.t;
    modules : 'a Modules.Module_map.t;
    functors : 'a Symbol.Application.Functor_map.t;
    module_types : 'a Modules.Module_type_map.t;
  }

  let empty =
    {
      symbols = Symbol.Map.empty;
      members = Member_map.empty;
      modules = Modules.Module_map.empty;
      functors = Symbol.Application.Functor_map.empty;
      module_types = Modules.Module_type_map.empty;
    }

  let find_opt referent t =
    match referent with
    | Symbol symbol -> Symbol.Map.find_opt symbol t.symbols
    | Member member -> Member_map.find_opt member t.members
    | Module { module_; name = _ } ->
        Modules.Module_map.find_opt module_ t.modules
    | Functor functor_ ->
        Symbol.Application.Functor_map.find_opt functor_ t.functors
    | Module_type { declares; name = _ } ->
        Modules.Module_type_map.find_opt declares t.module_types

  let add referent value t =
    match referent with
    | Symbol symbol ->
        { t with symbols = Symbol.Map.add symbol value t.symbols }
    | Member member ->
        { t with members = Member_map.add member value t.members }
    | Module { module_; name = _ } ->
        { t with modules = Modules.Module_map.add module_ value t.modules }
    | Functor functor_ ->
        {
          t with
          functors =
            Symbol.Application.Functor_map.add functor_ value t.functors;
        }
    | Module_type { declares; name = _ } ->
        {
          t with
          module_types =
            Modules.Module_type_map.add declares value t.module_types;
        }
end

let referent_of_module name : Modules.module_ -> referent = function
  | Plain module_ -> Module { name; module_ }
  | Functor { functor_; _ } -> Functor functor_

type written_in = In_function | In_module | In_module_type

let written_in_by_owner : Symbol.Owner.t -> written_in = function
  | Module_type -> In_module_type
  | In_file _ | Module _ | Parameter _ | Functor _ | Application _ -> In_module

let body_written_in body_id =
  match Symbol.Body_id.position body_id with
  | Written { place = In_function _; _ } -> In_function
  | Written { place = Top_level _; _ } | C_declaration _ ->
      written_in_by_owner (Symbol.Body_id.owner body_id)

type site = Declares_here of written_in | Uses_here
type place = { span : Source.Span.t; written_in : written_in }

type deprecated_kind =
  | Entity of Modules.entity_kind
  | Module
  | Functor
  | Module_type
  | Member

type deprecated = {
  name : string;
  kind : deprecated_kind;
  says : Attributes.mark;
}

type deprecated_member_filled = { value : Source.Span.t; member : deprecated }

type name = {
  span : Source.Span.t;
  referent : referent;
  site : site;
  bound_in : Modules.t option;
  deprecated : deprecated option;
}

let deprecated_if_marked name kind =
  Option.map (fun says -> { name; kind; says })

(* What the attribute says of [name], a module or a functor that [bound_in] has
   among its names. *)
let deprecated_module name (module_ : Modules.module_) ~bound_in =
  let kind =
    match module_ with
    | Plain _ -> (Module : deprecated_kind)
    | Functor _ -> Functor
  in
  Option.and_then (Modules.deprecated_module name) bound_in
  |> deprecated_if_marked name kind

let deprecated_module_type name (_ : Modules.t) ~bound_in =
  Option.and_then (Modules.deprecated_module_type name) bound_in
  |> deprecated_if_marked name Module_type

let deprecated_entity name ({ kind; deprecated; _ } : Modules.entity)
    ~bound_in:(_ : Modules.t option) =
  deprecated_if_marked name (Entity kind) deprecated

type path_looked_up = Modules.entity Modules.looked_up

let note_path (looked_up : path_looked_up) paths =
  match looked_up with
  | { found = Ok None | Error _; modules = []; _ } -> paths
  | { found = Ok (Some _); _ }
  | { found = Ok None | Error _; modules = _ :: _; _ } ->
      looked_up :: paths

(* The module that has the name of the next module of a path among its names,
   after [module_], which a name of the path stands for. A functor has no
   names. *)
let names_of : Modules.module_ -> Modules.t option = function
  | Plain module_ -> Some module_
  | Functor _ -> None

(* The names of the modules of a path, from the first, where [bound_in] has the
   first among its names. It gives the module that has the name after them. *)
let add_modules modules ~bound_in names =
  List.fold_left
    (fun (names, bound_in) ((token : Token.t), module_) ->
      let names =
        match Token.name token with
        | Some name ->
            {
              span = token.span;
              referent = referent_of_module name module_;
              site = Uses_here;
              bound_in;
              deprecated = deprecated_module name module_ ~bound_in;
            }
            :: names
        | None -> names
      in
      (names, names_of module_))
    (names, bound_in) (List.rev modules)

(* The names of a path, where [referent_of_last name found] is what its last
   name [name] stands for when the lookup found [found], and [bound_in_of_last]
   says whether that name has a binding: one of a module or a module type has,
   and one of an entity has none. [deprecated_of_last] is what the attribute says of
   it. *)
let add_looked_up referent_of_last ~bound_in_of_last ~deprecated_of_last
    ({ found; last; modules; first_found_in } : _ Modules.looked_up) names =
  let names, bound_in = add_modules modules ~bound_in:first_found_in names in
  match (found, last) with
  | Ok (Some found), Some (last : Token.t) -> (
      match Token.name last with
      | Some name ->
          {
            span = last.span;
            referent = referent_of_last name found;
            site = Uses_here;
            bound_in = bound_in_of_last bound_in;
            deprecated = deprecated_of_last name found ~bound_in;
          }
          :: names
      | None -> names)
  | (Ok _ | Error _), _ -> names

let add_entity_path =
  add_looked_up
    (fun _ ({ symbol; _ } : Modules.entity) -> Symbol symbol)
    ~bound_in_of_last:(fun (_ : Modules.t option) -> None)

let add_module_path = add_looked_up referent_of_module ~bound_in_of_last:Fun.id

let add_module_type_path =
  add_looked_up
    (fun name declares : referent -> Module_type { name; declares })
    ~bound_in_of_last:Fun.id

let add_path = add_entity_path ~deprecated_of_last:deprecated_entity

(* A name that a `using` brings in is warned of where it is used. *)
let add_brought_in (brought_in : Modules.brought_in) =
  let deprecated_of_last _ _ ~bound_in:_ = None in
  match brought_in with
  | Entity_named looked_up -> add_entity_path ~deprecated_of_last looked_up
  | Module_named looked_up -> add_module_path ~deprecated_of_last looked_up
  | Module_type_named looked_up ->
      add_module_type_path ~deprecated_of_last looked_up

(* What the name of a module or a module type does where [Modules] noted it
   with [naming] and [owner]. An alias declares nothing new: it names again what
   is declared above it. But one that defines what the interface declares is a
   declaration of that, as a definition with a body is. *)
let site (naming : Modules.naming) owner =
  match naming with
  | Made_here | Defines_declared -> Declares_here (written_in_by_owner owner)
  | Alias -> Uses_here

let add_noted_by_modules (noted : Modules.noted_name) names =
  match noted with
  | Declares { span; entity = { symbol; kind; deprecated; _ } } ->
      {
        span;
        referent = Symbol symbol;
        site = Declares_here (written_in_by_owner (Symbol.owner symbol));
        bound_in = None;
        deprecated =
          deprecated_if_marked (Symbol.name symbol) (Entity kind) deprecated;
      }
      :: names
  | Declares_module { span; name; module_; owner; naming; bound_in } ->
      let bound_in = Some bound_in in
      {
        span;
        referent = referent_of_module name module_;
        site = site naming owner;
        bound_in;
        deprecated = deprecated_module name module_ ~bound_in;
      }
      :: names
  | Declares_module_type { span; name; declares; owner; naming; bound_in } ->
      let bound_in = Some bound_in in
      {
        span;
        referent = Module_type { name; declares };
        site = site naming owner;
        bound_in;
        deprecated = deprecated_module_type name declares ~bound_in;
      }
      :: names
  | Refines { span; symbol } ->
      {
        span;
        referent = Symbol symbol;
        site = Uses_here;
        bound_in = None;
        deprecated = None;
      }
      :: names
  | Module_path looked_up ->
      add_module_path ~deprecated_of_last:deprecated_module looked_up names
  | Module_type_path looked_up ->
      add_module_type_path ~deprecated_of_last:deprecated_module_type looked_up
        names
  | Brings_in brought_in -> add_brought_in brought_in names

type t = { by_start : name array; declarations : place list Referent_map.t }

let starts_before a b = Source.Offset.compare a.span.start b.span.start

(* Whether [name] is a repeat of one of the names that start where it does,
   among the first [kept] of [names], which are sorted. There are at most three
   of those, as a name stands for at most an entity, a module and a module
   type. *)
let rec is_repeat names ~kept name =
  kept > 0
  && starts_before names.(kept - 1) name = 0
  && (same names.(kept - 1).referent name.referent
     || is_repeat names ~kept:(kept - 1) name)

(* Sorts [names] and drops the repeats in place, and gives how many are kept.
   Two names at one start that stand for one thing are one name, recorded twice,
   as a check can look at an expression twice. Two that stand for different
   things are both kept, as a `using` can bring in an entity and a module by
   one name. *)
let sort_without_repeats names =
  Array.stable_sort starts_before names;
  let kept = ref 0 in
  names
  |> Array.iter (fun name ->
      if not (is_repeat names ~kept:!kept name) then (
        names.(!kept) <- name;
        incr kept));
  !kept

(* Goes from the last name to the first, so that the places of each are in the
   order of the text. *)
let add_declaration { span; referent; site; bound_in = _; deprecated = _ }
    declarations =
  match site with
  | Uses_here -> declarations
  | Declares_here written_in ->
      let later =
        Referent_map.find_opt referent declarations |> Option.value ~default:[]
      in
      Referent_map.add referent ({ span; written_in } :: later) declarations

let of_names names =
  let all = Array.of_list names in
  let kept = sort_without_repeats all in
  let by_start =
    if kept = Array.length all then all else Array.sub all 0 kept
  in
  {
    by_start;
    declarations = Array.fold_right add_declaration by_start Referent_map.empty;
  }

(* The index after the last name that starts at [offset] or before, by a
   binary search. *)
let after_last_starting_by { by_start; _ } offset =
  let rec search ~low ~high =
    if low >= high then low
    else
      let middle = (low + high) / 2 in
      if Source.Offset.compare by_start.(middle).span.start offset <= 0 then
        search ~low:(middle + 1) ~high
      else search ~low ~high:middle
  in
  search ~low:0 ~high:(Array.length by_start)

(* The names among the first [after] of [by_start] that start where the last of
   them does, which is at [start], with [found]. *)
let rec starting_at by_start ~after start found =
  if after > 0 && Source.Offset.equal by_start.(after - 1).span.start start then
    starting_at by_start ~after:(after - 1) start (by_start.(after - 1) :: found)
  else found

let at t offset =
  match after_last_starting_by t offset with
  | 0 -> []
  | after ->
      let last = t.by_start.(after - 1) in
      if Source.Offset.compare offset last.span.stop < 0 then
        starting_at t.by_start ~after last.span.start []
      else []

let places { declarations; _ } referent =
  Referent_map.find_opt referent declarations |> Option.value ~default:[]
