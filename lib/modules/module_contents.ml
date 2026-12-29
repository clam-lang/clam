include Module_contents_intf.Representation
open Ast
module Module_id = Symbol.Module_id
module Instance_id = Symbol.Instance_id
module Body_id = Symbol.Body_id

let nothing_used =
  {
    named_entities = Names.empty;
    named_modules = Names.empty;
    named_module_types = Names.empty;
    opened = [];
  }

let empty id =
  {
    id;
    header_files = [];
    entities = Names.empty;
    modules = Names.empty;
    undefined_modules = String.Set.empty;
    module_types = Names.empty;
    own_module_types = String.Set.empty;
    tags = Names.empty;
    unusable_macros = Names.empty;
    used = nothing_used;
    next_index = 0;
    bodies = Of_file;
    around = None;
    written = Offsets.empty;
  }

let id m = m.id

let pp_name ppf m =
  match m.bodies with
  | Instance { owner = Module path | Parameter path | Functor { path; _ }; _ }
    ->
      Format.pp_print_string ppf (String.concat "::" path)
  | Instance _ | Of_file | Written_in _ ->
      Format.pp_print_string ppf (Module_id.name m.id)

let header_files m = m.header_files
let find name m = Names.find_opt name m.entities
let find_module name m = Names.find_opt name m.modules
let find_module_type name m = Names.find_opt name m.module_types
let within ~around m = { m with around = Some around }
let written ~start m = Offsets.find_opt start m.written
let next_index m = m.next_index

type functor_body = { owner : Symbol.Owner.t; names : t; decls : decl list }

let in_functor decl m =
  match (Module_decl.form decl, span decl) with
  | Some (Functor_with_body { body; _ }), Some { start; _ } -> (
      match written ~start m with
      | Some (Functor_body { owner; parameters; contents }) ->
          let around = within ~around:m parameters in
          Some
            {
              owner;
              names = within ~around contents;
              decls = Module_body.decls body;
            }
      | Some
          ( Body _ | Refined _ | Ascribed _ | Declared _ | Defined _
          | Parameter _ )
      | None ->
          None)
  | ( Some
        ( Functor_with_body _ | Functor_declared _ | Module_with_body _
        | Module_bound _ | Module_declared ),
      _ )
  | None, _ ->
      None

let entities m =
  Names.bindings m.entities
  |> List.filter_map (function
    | _, Known entity -> Some entity
    | _, (Unknown | Not_implemented _) -> None)

let rec nested_pairs path declared other =
  let nested name =
    match (find_module name declared, find_module name other) with
    | Some (Known (Plain declared)), Some (Known (Plain other)) ->
        nested_pairs (path @ [ name ]) declared other
    | _ -> []
  in
  { path; declared; other }
  :: List.concat_map nested (String.Set.elements declared.undefined_modules)

let pair_with declared other = nested_pairs [] declared other

let pair_module_types pairs =
  let module_type_of { path; other; _ } name wanted =
    match (wanted, find_module_type name other) with
    | Known wanted, Some (Known found) when wanted != found ->
        Some (nested_pairs (path @ [ name ]) wanted found)
    | _ -> None
  in
  pairs
  |> List.concat_map (fun pair ->
      Names.bindings pair.declared.module_types
      |> List.filter_map (fun (name, wanted) -> module_type_of pair name wanted))

let symbol_in m symbol =
  match find (Symbol.name symbol) m with
  | Some (Known (entity : entity)) -> Some entity.symbol
  | Some (Unknown | Not_implemented _) | None -> None

let counterpart pairs symbol =
  pairs
  |> List.find_map (fun { declared; other; _ } ->
      match symbol_in declared symbol with
      | Some own when Symbol.equal own symbol -> symbol_in other symbol
      | Some _ | None -> None)

let has_body m id =
  Module_id.equal m.id (Body_id.module_id id)
  &&
  match (m.bodies, Body_id.instance id) with
  | Of_file, _ -> true
  | Written_in { origin; span }, None ->
      let start = Body_id.start id in
      Body_id.place id = Top_level origin
      && span.start <= start && start < span.stop
  | Instance { instance; _ }, Some other -> Instance_id.equal instance other
  | Written_in _, Some _ | Instance _, None -> false

let instance_body m id =
  match m.bodies with
  | Instance { instance; owner } -> Body_id.instantiate id instance ~owner
  | Of_file | Written_in _ -> failwith "a module type that is not an instance"

(* Headers share one set of names, so what is not implemented is the same as
   anything else of C's by its name. *)
let same_entity a b =
  match (a, b) with
  | Known a, Known b -> Symbol.equal a.symbol b.symbol
  | Known { symbol; _ }, Not_implemented _
  | Not_implemented _, Known { symbol; _ } ->
      Module_id.equal (Symbol.module_id symbol) Module_id.c
  | Not_implemented _, Not_implemented _ | Unknown, _ | _, Unknown -> true

(* Every list of headers is a module with the one id, and one that is given a
   module type has that of its file. *)
let same_module a b =
  match (a, b) with
  | ( Known (Plain ({ bodies = Of_file; _ } as a)),
      Known (Plain ({ bodies = Of_file; _ } as b)) ) ->
      a == b
      || (Module_id.equal a.id b.id && not (Module_id.equal a.id Module_id.c))
  | Known (Plain a), Known (Plain b) | Known (Functor a), Known (Functor b) ->
      a == b
  | Known (Plain _), Known (Functor _) | Known (Functor _), Known (Plain _) ->
      false
  | (Known _ | Unknown | Not_implemented _), _ -> true

(* Each is made where it is declared, and shared by all who name it. *)
let same_module_type a b =
  match (a, b) with
  | Known a, Known b -> a == b
  | (Known _ | Unknown | Not_implemented _), _ -> true
