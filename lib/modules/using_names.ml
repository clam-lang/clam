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
  | None, Some (Declared_at earlier), (Known _ | Not_implemented _) ->
      twice earlier
  | None, Some (Declared_in declared_by), (Known _ | Not_implemented _) ->
      Error (already_defined ~declared_by name span)
  | None, Some _, Unknown -> Ok names
  | None, None, _ -> Ok (Names.add name named names)

type brought = {
  as_entity : entity entry option;
  as_module : module_ entry option;
  as_module_type : t entry option;
}
(** What a name is in the module a [using] takes it from. *)

let brought source ~module_name (token : Token.t) name =
  let unknown =
    {
      as_entity = Some Unknown;
      as_module = Some Unknown;
      as_module_type = Some Unknown;
    }
  in
  match source with
  | None -> (unknown, [])
  | Some m -> (
      let as_entity = find name m in
      let as_module = find_module name m in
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
let use_name module_id ~(taken : taken) (source : source) ~module_name
    (used, diagnostics) (token : Token.t) =
  match Token.name token with
  | None -> (used, diagnostics)
  | Some name ->
      let { as_entity; as_module; as_module_type }, missing =
        brought source.contents ~module_name token name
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
        add ~same:same_module
          ~either:(module_of_another_file module_id)
          ~taken:taken.module_ as_module used.named_modules
      in
      let named_module_types, module_type_clash =
        add ~same:same_module_type ~either:Fun.const ~taken:taken.module_type
          as_module_type used.named_module_types
      in
      ( { used with named_entities; named_modules; named_module_types },
        diagnostics @ missing @ entity_clash @ module_clash @ module_type_clash
      )

let rec all_but_last = function
  | [] | [ _ ] -> []
  | first :: rest -> first :: all_but_last rest

let bring_in ~taken ~first_named decl module_ =
  let used = module_.used in
  let source segments =
    let from contents =
      { contents; start = Path_lookup.start segments module_ }
    in
    match List.rev segments with
    | [] -> (from None, [])
    | last :: _ -> (
        match
          Path_lookup.module_of_path ~first_named segments module_
          |> Path_lookup.plain_module last
        with
        | Ok contents -> (from contents, [])
        | Error diagnostic -> (from None, [ diagnostic ]))
  in
  let names segments tokens =
    let module_name = Format.asprintf "%a" pp_segments segments in
    let source, diagnostics = source segments in
    tokens
    |> List.fold ~init:(used, diagnostics)
         (use_name module_.id ~taken source ~module_name)
  in
  match Using_decl.form decl with
  | None -> (used, [])
  | Some (Using_module path) ->
      let segments = Path.segments path in
      let source, diagnostics = source segments in
      let path = Format.asprintf "%a" pp_segments segments in
      ({ used with opened = used.opened @ [ { path; source } ] }, diagnostics)
  | Some (Using_names { path; names = tokens }) ->
      names (Path.segments path) tokens
  | Some (Using_name path) -> (
      let segments = Path.segments path in
      match (all_but_last segments, List.rev segments) with
      | [], _ | _, [] -> (used, [])
      | (_ :: _ as segments), last :: _ -> names segments [ last ])
