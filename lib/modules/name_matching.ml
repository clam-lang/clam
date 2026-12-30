open Module_contents
open Errors
module Instance_id = Symbol.Instance_id

type definitions = {
  defined_as : Instance.becomes;
  awaited : Instance_id.Set.t;
}

let nothing_declared =
  { defined_as = Instance_id.Map.empty; awaited = Instance_id.Set.empty }

let await declared definitions =
  pair_with declared declared
  |> List.fold ~init:definitions (fun definitions ({ declared; _ } : paired) ->
      match declared.bodies with
      | Instance { instance; _ } ->
          {
            defined_as = Instance_id.Map.remove instance definitions.defined_as;
            awaited = Instance_id.Set.add instance definitions.awaited;
          }
      | Of_file | Written_in _ -> definitions)

let define ~declared ~implementation definitions =
  pair_with declared implementation
  |> List.fold ~init:definitions
       (fun { defined_as; awaited } ({ declared; other; _ } : paired) ->
         let awaited =
           match declared.bodies with
           | Instance { instance; _ } -> Instance_id.Set.remove instance awaited
           | Of_file | Written_in _ -> awaited
         in
         {
           defined_as =
             Instance.add_becomes ~from:declared ~into:other defined_as;
           awaited;
         })

let follow { defined_as; _ } module_ =
  let rec from ~seen module_ =
    let id = instance_id module_ in
    match
      (id, Option.and_then (Fun.flip Instance_id.Map.find_opt defined_as) id)
    with
    | None, _ | _, None -> module_
    | Some _, Some next when next == module_ -> module_
    | Some id, Some _ when Instance_id.Set.mem id seen ->
        failwith "a module that is defined as itself"
    | Some id, Some next -> from ~seen:(Instance_id.Set.add id seen) next
  in
  from ~seen:Instance_id.Set.empty module_

type unmatched = { missing : string list; differing : Diagnostic.t list }

(** Whether one has to have everything that the other has, or be the same. *)
type strictness = At_least | Exactly

type compared = {
  pairs : paired list;
  of_module_type : paired list;
      (** what the module type declares, each with itself *)
  definitions : definitions;
}
(** The modules that a name can stand for on the two sides. *)

let written_path path name = String.concat "::" (path @ [ name ])

let match_entity ~asked_by span ~path implementation unmatched name entry =
  let found = find name implementation in
  let name = written_path path name in
  match (entry, found) with
  | (Unknown | Not_implemented _), _ | _, Some Unknown -> unmatched
  | Known (wanted : entity), Some (Known found) when wanted.kind = found.kind ->
      unmatched
  | Known wanted, Some (Known found) ->
      let diagnostic =
        kind_not_as_asked ~asked_by name span ~wanted:wanted.kind
          ~found:found.kind
      in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Known _, Some (Not_implemented what) ->
      let diagnostic = Diagnostic.not_implemented span what in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Known _, None -> { unmatched with missing = name :: unmatched.missing }

(* A module that is declared by its module type has it already, so only a functor
   cannot be there. *)
let match_module span ~path implementation unmatched name _ =
  match find_module name implementation with
  | None ->
      let name = written_path path name in
      { unmatched with missing = name :: unmatched.missing }
  | Some (Known (Functor _)) ->
      let diagnostic = functor_not_applied (written_path path name) span in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Some (Known (Plain _) | Unknown | Not_implemented _) -> unmatched

(* What a module type binds with `=` has to be that same module, and an alias of
   one that it declares has to be what that one is matched with:

     module type Outer {                  // a.clm
         module inner : Inner;            module inner = #include "shape";
         module again = inner;            module again = inner;
     }

   `again` in `a` is `shape`, which is right as `inner` is `shape` too. If `a`
   has no `inner`, then that is the error, and not `again`. One that this file has
   still to define can be any module. *)
let same_binding { pairs; of_module_type; definitions } wanted found =
  let is_awaited = function
    | Known (Plain { bodies = Instance { instance; _ }; _ }) ->
        Instance_id.Set.mem instance definitions.awaited
    | Known (Plain _ | Functor _) | Unknown | Not_implemented _ -> false
  in
  let real = function
    | Known (Plain module_) ->
        Known (Plain (follow definitions (aliased module_)))
    | (Known (Functor _) | Unknown | Not_implemented _) as entry -> entry
  in
  let same_module a b =
    let a = real a and b = real b in
    is_awaited a || is_awaited b || same_module a b
  in
  let matched_with wanted =
    pairs
    |> List.find_map (fun { declared; other; _ } ->
        if declared == wanted then Some other else None)
  in
  let is_declared wanted =
    List.exists
      (fun ({ declared; _ } : paired) -> declared == wanted)
      of_module_type
  in
  match wanted with
  | Known (Plain wanted_module) -> (
      let wanted_module = aliased wanted_module in
      match matched_with wanted_module with
      | Some other -> same_module (Known (Plain other)) found
      | None -> is_declared wanted_module || same_module wanted found)
  | Known (Functor _) | Unknown | Not_implemented _ -> same_module wanted found

(* Whether [wanted] is an alias by the name of another module in the module type,
   and [found] is of a parameter, where such an alias is a module of its own. *)
let is_own_in_parameter wanted found =
  let is_in_module_type = function
    | { bodies = Instance { owner = Module_type; _ }; _ } -> true
    | { bodies = Instance _ | Of_file | Written_in _; _ } -> false
  in
  match (wanted, found) with
  | ( Known (Plain { alias_of = Some { module_; start }; _ }),
      Known
        (Plain
           {
             bodies =
               ( Instance { owner = Parameter _; _ }
               | Instance { names = Of_parameter; _ } );
             _;
           }) ) ->
      is_in_module_type module_ || Option.exists is_in_module_type start
  | (Known _ | Unknown | Not_implemented _), _ -> false

let match_binding ~asked_by compared span ~path implementation unmatched name
    wanted =
  let found = find_module name implementation in
  let name = written_path path name in
  match found with
  | None -> { unmatched with missing = name :: unmatched.missing }
  | Some found when same_binding compared wanted found -> unmatched
  | Some found ->
      let diagnostic =
        if is_own_in_parameter wanted found then
          alias_is_own_in_parameter ~asked_by name span
        else module_not_the_same ~asked_by name span
      in
      { unmatched with differing = diagnostic :: unmatched.differing }

let name_difference strictness path wanted found =
  let only_in a b =
    Names.bindings a
    |> List.find_opt (fun (name, _) -> not (Names.mem name b))
    |> Option.map (fun (name, _) -> written_path path name)
  in
  match (strictness, only_in wanted found, only_in found wanted) with
  | _, Some name, _ -> Some (Not_in_module name)
  | Exactly, None, Some name -> Some (Only_in_module name)
  | At_least, None, Some _ | _, None, None -> None

let entity_difference strictness path name (wanted : entity entry) found =
  let name = written_path path name in
  match (wanted, found) with
  | Known wanted, Known found when wanted.kind <> found.kind ->
      Some (Kind { name; wanted = wanted.kind; found = found.kind })
  | Known { kind = Type; completeness = wanted; _ }, Known { completeness; _ }
    when strictness = Exactly && wanted <> completeness ->
      Some (Abstract_in_one name)
  | (Known _ | Unknown | Not_implemented _), _ -> None

(* The first of the names in both that [difference] finds something for. *)
let first_difference difference wanted found =
  Names.bindings wanted
  |> List.find_map (fun (name, wanted) ->
      Names.find_opt name found |> Option.and_then (difference name wanted))

(* How two module types differ, by name. If they have to be the same, each has all
   that the other has, as in OCaml. For

     module type In { int f(); }
     module type In { int f(); int more(); }

   a module with only an `f` is an `In` for the first, and not for the second. So
   neither can stand for the other.

   They can use what is declared around them, so [compared] has that too. *)
let rec module_type_difference strictness compared wanted found =
  let pairs = pair_with wanted found in
  let compared =
    {
      compared with
      pairs = pairs @ compared.pairs;
      of_module_type = pair_with wanted wanted @ compared.of_module_type;
    }
  in
  List.find_map (pair_difference strictness compared) pairs

and pair_difference strictness compared
    { path; declared = wanted; other = found } =
  let is_declared module_ name =
    String.Set.mem name module_.undefined_modules
  in
  let module_ name wanted_entry found_entry =
    match (is_declared wanted name, is_declared found name) with
    | true, true -> None
    | true, false when strictness = At_least -> None
    | false, false when same_binding compared wanted_entry found_entry -> None
    | true, false | false, true | false, false ->
        Some (Another_module (written_path path name))
  in
  let module_type name wanted found =
    match (wanted, found) with
    | Known a, Known b when a != b ->
        module_type_difference Exactly compared a b
        |> Option.map (inside_module_type (written_path path name))
    | (Known _ | Unknown | Not_implemented _), _ -> None
  in
  [
    (fun () -> name_difference strictness path wanted.entities found.entities);
    (fun () -> name_difference strictness path wanted.modules found.modules);
    (fun () ->
      name_difference strictness path wanted.module_types found.module_types);
    (fun () ->
      first_difference
        (entity_difference strictness path)
        wanted.entities found.entities);
    (fun () -> first_difference module_ wanted.modules found.modules);
    (fun () ->
      first_difference module_type wanted.module_types found.module_types);
  ]
  |> List.find_map (fun difference -> difference ())

let asked_for_more ~definitions ~asked ~declared =
  let nothing_around = { pairs = []; of_module_type = []; definitions } in
  module_type_difference At_least nothing_around asked declared

let match_module_type ~asked_by compared span ~path implementation unmatched
    name wanted =
  let found = find_module_type name implementation in
  let name = written_path path name in
  match (wanted, found) with
  | _, None -> { unmatched with missing = name :: unmatched.missing }
  | Known wanted, Some (Known found) when wanted != found -> (
      match module_type_difference Exactly compared wanted found with
      | None -> unmatched
      | Some difference ->
          let diagnostic =
            module_type_not_the_same ~asked_by name difference span
          in
          { unmatched with differing = diagnostic :: unmatched.differing })
  | (Known _ | Unknown | Not_implemented _), Some _ -> unmatched

let match_names ~asked_by span compared { path; declared; other } unmatched =
  let each match_ names unmatched =
    Names.fold
      (fun name entry unmatched -> match_ span ~path other unmatched name entry)
      names unmatched
  in
  (* Those that are declared by their module type are paired. *)
  let by_type, by_binding =
    Names.partition
      (fun name _ -> String.Set.mem name declared.undefined_modules)
      declared.modules
  in
  unmatched
  |> each (match_entity ~asked_by) declared.entities
  |> each match_module by_type
  |> each (match_binding ~asked_by compared) by_binding
  |> each (match_module_type ~asked_by compared) declared.module_types

let mismatches ~asked_by ~at:span ~definitions ~module_type ~implementation =
  let { missing; differing } =
    let pairs = pair_with module_type implementation in
    let compared =
      { pairs; of_module_type = pair_with module_type module_type; definitions }
    in
    pairs
    |> List.fold ~init:{ missing = []; differing = [] } (fun unmatched pair ->
        match_names ~asked_by span compared pair unmatched)
  in
  match List.rev missing with
  | [] -> differing
  | missing -> not_all_declared ~asked_by missing span :: differing

let depends_on_awaited ~at ~definitions ~module_type ~implementation =
  let definitions = { definitions with awaited = Instance_id.Set.empty } in
  mismatches ~asked_by:Module_type ~at ~definitions ~module_type ~implementation
  |> List.is_empty |> not
