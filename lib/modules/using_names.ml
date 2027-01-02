open Module_contents
open Ast
open Errors

type earlier = Declared_at of Source.Span.t | Declared_in of declared_by

type taken = {
  entity : string -> earlier option;
  module_ : string -> earlier option;
  module_type : string -> earlier option;
}

let pp_segments ppf segments =
  let pp_separator ppf () = Format.pp_print_string ppf "::" in
  let pp_segment ppf (token : Token.t) = Token.pp_spelling ppf token.kind in
  Format.pp_print_list ~pp_sep:pp_separator pp_segment ppf segments

(* Adds what a `using` names to [names], those that the `using`s before it gave.
   Naming the same thing twice is fine. A name that the file declares itself
   ([taken]), or that an earlier `using` gave another thing, is an error.
   [either] chooses between two that are the same. *)
let add_named ~same ~either ~taken name ({ entry; span; source } as named) names
    =
  let twice earlier = Error (declared_twice name span ~earlier) in
  match (Names.find_opt name names, taken name, entry) with
  | Some earlier, _, _ when same earlier.entry entry ->
      let entry = either earlier.entry entry in
      Ok (Names.add name { earlier with entry; source } names)
  | Some earlier, _, _ -> twice earlier.span
  | None, Some (Declared_at earlier), (Known _ | Unusable _) -> twice earlier
  | None, Some (Declared_in declared_by), (Known _ | Unusable _) ->
      Error (already_defined ~declared_by name span)
  | None, Some _, Unknown -> Ok names
  | None, None, _ -> Ok (Names.add name named names)

type brought = {
  as_entity : entity entry option;
  as_module : module_ place entry option;
  as_module_type : t entry option;
}
(** What a name is in the module a [using] takes it from. *)

type name_named =
  | Entity_named of entity Path_lookup.looked_up
  | Module_named of module_ Path_lookup.looked_up
  | Module_type_named of t Path_lookup.looked_up

(* The name [token] of a `using`, as a path of one name that is found in [from],
   once for each thing that it brings in: an entity, a module and a module type
   can have one name. *)
let names_named ~loaded (token : Token.t) ~from
    { as_entity; as_module; as_module_type } =
  let looked_up found : _ Path_lookup.looked_up =
    {
      found = Ok (Some found);
      last = Some token;
      modules = [];
      first_found_in = from;
    }
  in
  let named make : _ entry option -> name_named list = function
    | Some (Known found) -> [ make (looked_up found) ]
    | Some (Unknown | Unusable _) | None -> []
  in
  named (fun found -> Entity_named found) as_entity
  @ named
      (fun found -> Module_named found)
      (Option.map (entry_at ~loaded) as_module)
  @ named (fun found -> Module_type_named found) as_module_type

let brought ~loaded source ~module_name (token : Token.t) name =
  let unknown =
    {
      as_entity = Some Unknown;
      as_module = Some Unknown;
      as_module_type = Some Unknown;
    }
  in
  match source with
  | None -> (unknown, [])
  | Some place -> (
      let m = Loaded.at place loaded in
      let as_entity = find name m in
      let as_module =
        find_module ~loaded name m |> Option.map (place_entry ~loaded)
      in
      let as_module_type = find_module_type name m in
      match
        (as_entity, as_module, as_module_type, Names.find_opt name m.tags)
      with
      | None, None, None, Some { kind; _ } ->
          (unknown, [ tag_in_using name token.span ~module_name kind ])
      | None, None, None, None ->
          ( unknown,
            [
              Path_lookup.explained name token [ m ]
                ~otherwise:(not_in_module name token.span ~module_name);
            ] )
      | _ -> ({ as_entity; as_module; as_module_type }, []))

(* Brings in one name of `using m::{a, b};`. A name can stand for a module, a
   module type and a function or the like, all at once, and all are brought
   in. *)
let use_name ~loaded module_id ~(taken : taken) (source : source) ~module_name
    (used, diagnostics, named) (token : Token.t) =
  match Token.name token with
  | None -> (used, diagnostics, named)
  | Some name ->
      let { as_entity; as_module; as_module_type }, missing =
        brought ~loaded source.contents ~module_name token name
      in
      let add ~same ~either ~taken entry names =
        match entry with
        | None -> (names, [])
        | Some entry -> (
            match
              add_named ~same ~either ~taken name
                { entry; span = token.span; source }
                names
            with
            | Ok names -> (names, [])
            | Error diagnostic -> (names, [ diagnostic ]))
      in
      let named_entities, entity_clash =
        add ~same:same_entity
          ~either:(entity_of_another_file module_id)
          ~taken:taken.entity as_entity used.named_entities
      in
      let named_modules, module_clash =
        add
          ~same:(fun a b ->
            same_module (entry_at ~loaded a) (entry_at ~loaded b))
          ~either:(fun a b ->
            module_of_another_file module_id (entry_at ~loaded a)
              (entry_at ~loaded b)
            |> place_entry ~loaded)
          ~taken:taken.module_ as_module used.named_modules
      in
      let named_module_types, module_type_clash =
        add ~same:same_module_type ~either:Fun.const ~taken:taken.module_type
          as_module_type used.named_module_types
      in
      ( { used with named_entities; named_modules; named_module_types },
        diagnostics @ missing @ entity_clash @ module_clash @ module_type_clash,
        names_named ~loaded token
          ~from:
            (Option.map (fun place -> Loaded.at place loaded) source.contents)
          { as_entity; as_module; as_module_type }
        :: named )

let rec all_but_last = function
  | [] | [ _ ] -> []
  | first :: rest -> first :: all_but_last rest

type brought_in = {
  used : used;
  diagnostics : Diagnostic.t list;
  module_path : module_ Path_lookup.looked_up option;
  names_named : name_named list;
}

(* The module that a `using` reads names from, what is wrong with its path, and
   the path as it was looked up. *)
type read_from = {
  from : source;
  wrong : Diagnostic.t list;
  looked_up : module_ Path_lookup.looked_up option;
}

let bring_in ~loaded ~taken ~first_named decl (module_ : t) =
  let used = module_.used in
  let read_from segments =
    let from contents =
      {
        contents = Option.map (place ~loaded) contents;
        start = Path_lookup.start ~loaded segments module_;
      }
    in
    match List.rev segments with
    | [] -> { from = from None; wrong = []; looked_up = None }
    | last :: _ -> (
        let looked_up =
          Path_lookup.module_of_path ~loaded ~first_named segments module_
        in
        match Path_lookup.plain_module last looked_up.found with
        | Ok contents ->
            { from = from contents; wrong = []; looked_up = Some looked_up }
        | Error diagnostic ->
            {
              from = from None;
              wrong = [ diagnostic ];
              looked_up = Some looked_up;
            })
  in
  let names segments tokens =
    let module_name = Format.asprintf "%a" pp_segments segments in
    let { from; wrong; looked_up } = read_from segments in
    let used, diagnostics, names_named =
      tokens
      |> List.fold ~init:(used, wrong, [])
           (use_name ~loaded module_.id ~taken from ~module_name)
    in
    {
      used;
      diagnostics;
      module_path = looked_up;
      names_named = List.concat names_named;
    }
  in
  match Using_decl.form decl with
  | None -> { used; diagnostics = []; module_path = None; names_named = [] }
  | Some (Using_module path) ->
      let segments = Path.segments path in
      let { from; wrong; looked_up } = read_from segments in
      let path = Format.asprintf "%a" pp_segments segments in
      {
        used = { used with opened = used.opened @ [ { path; source = from } ] };
        diagnostics = wrong;
        module_path = looked_up;
        names_named = [];
      }
  | Some (Using_names { path; names = tokens }) ->
      names (Path.segments path) tokens
  | Some (Using_name path) -> (
      let segments = Path.segments path in
      match (all_but_last segments, List.rev segments) with
      | [], _ | _, [] ->
          { used; diagnostics = []; module_path = None; names_named = [] }
      | (_ :: _ as segments), last :: _ -> names segments [ last ])
