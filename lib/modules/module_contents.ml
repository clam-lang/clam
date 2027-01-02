include Module_contents_intf.Representation
open Ast
module Module_id = Symbol.Module_id
module Instance_id = Symbol.Instance_id
module Body_id = Symbol.Body_id

let owner_in_functor functor_ : Symbol.Owner.t =
  Functor { functor_; path = []; declared = By_body }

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
    included_by = None;
    entities = Names.empty;
    modules = Names.empty;
    undefined_modules = String.Set.empty;
    module_types = Names.empty;
    deprecated_modules = Names.empty;
    deprecated_module_types = Names.empty;
    other_names = Not_declared;
    given_types = String.Set.empty;
    tags = Names.empty;
    unusable_macros = Names.empty;
    used = nothing_used;
    first_index = 0;
    next_index = 0;
    bodies = Of_file;
    around = None;
    alias_of = None;
    written = Source.Offset.Map.empty;
    defined_by_others = Functor_map.empty;
    applied_as = None;
    whole = None;
    given_functors = [];
    shown_functors = [];
  }

let id m = m.id

let pp_name ppf m =
  match m.bodies with
  | Instance
      { owner = Module path | Parameter { path; _ } | Functor { path; _ }; _ }
  | Module_body { owner = In_file path | Functor { path; _ }; _ } ->
      Format.pp_print_string ppf (String.concat "::" path)
  | Instance _ | Module_body _ | Of_file | Written_in _ ->
      Format.pp_print_string ppf (Module_id.name m.id)

let header_files m = m.header_files

module Header_imports = Map.Make (struct
  type t = header_import

  let compare (a : header_import) (b : header_import) =
    match Module_id.compare a.included_by b.included_by with
    | 0 -> List.compare Symbol.Header_id.compare a.files b.files
    | order -> order
end)

(* The names of a header are the same in every file, and each remembers which
   file includes it. *)
let as_included_by module_id m =
  let remember : entity entry -> entity entry = function
    | Known ({ symbol; _ } as entity) ->
        Known { entity with symbol = Symbol.include_by symbol module_id }
    | (Unknown | Unusable _) as entry -> entry
  in
  {
    m with
    included_by = Some module_id;
    entities = Names.map remember m.entities;
  }

module Loaded = struct
  type module_ = t

  type t = {
    files : module_ Module_id.Map.t;
    headers : module_ Lazy.t Header_imports.t;
        (* A header can have thousands of names, and most files that reach one
           never look into it. *)
  }

  let empty = { files = Module_id.Map.empty; headers = Header_imports.empty }

  let add m loaded =
    let add_once = function
      | None -> Some m
      | Some _ -> failwith "a file that was read before"
    in
    { loaded with files = Module_id.Map.update m.id add_once loaded.files }

  let add_headers ~included_by m loaded =
    let add_once = function
      | None -> Some (lazy (as_included_by included_by m))
      | Some _ as before -> before
    in
    let import = { files = m.header_files; included_by } in
    {
      loaded with
      headers = Header_imports.update import add_once loaded.headers;
    }

  let file module_id loaded =
    match Module_id.Map.find_opt module_id loaded.files with
    | Some m -> m
    | None -> failwith "a file that was not read"

  let header_import import loaded =
    match Header_imports.find_opt import loaded.headers with
    | Some m -> Lazy.force m
    | None -> failwith "C headers that were not read"

  let headers ~files ~included_by = header_import { files; included_by }

  let at place loaded =
    match place with
    | Here m -> m
    | File module_id -> file module_id loaded
    | Headers import -> header_import import loaded

  (* Where [loaded] has the very value [m], if it does. *)
  let find_place m loaded =
    match m.included_by with
    | Some included_by ->
        let import = { files = m.header_files; included_by } in
        Header_imports.find_opt import loaded.headers
        |> Option.and_then (fun found ->
            if Lazy.is_val found && Lazy.force found == m then
              Some (Headers import)
            else None)
    | None ->
        Module_id.Map.find_opt m.id loaded.files
        |> Option.and_then (fun found ->
            if found == m then Some (File m.id) else None)
end

(* [Loaded.find_place] asks whether it is the same value. That decides only how
   it is kept: a copy of a file would be kept as it is, and mean the same. *)
let place ~loaded m =
  match m.bodies with
  | Of_file -> Loaded.find_place m loaded |> Option.value ~default:(Here m)
  | Written_in _ | Module_body _ | Instance _ -> Here m

let entry_at ~loaded = function
  | Known (Here module_) -> Known module_
  | Known (File module_id) -> Known (Plain (Loaded.file module_id loaded))
  | Known (Headers import) -> Known (Plain (Loaded.header_import import loaded))
  | (Unknown | Unusable _) as entry -> entry

let place_entry ~loaded = function
  | Known (Plain m as module_) ->
      Known
        (match place ~loaded m with
        | File module_id -> File module_id
        | Headers import -> Headers import
        | Here _ -> Here module_)
  | Known (Functor _ as module_) -> Known (Here module_)
  | (Unknown | Unusable _) as entry -> entry

let entry_of name m names =
  match (Names.find_opt name names, m.other_names) with
  | (Some _ as entry), _ -> entry
  | None, Not_known -> Some Unknown
  | None, Not_declared -> None

let find name m = entry_of name m m.entities

let find_module ~loaded name m =
  entry_of name m m.modules |> Option.map (entry_at ~loaded)

let find_module_type name m = entry_of name m m.module_types
let within ~around (m : t) = { m with around = Some around }
let next_index m = m.next_index

let instance_id m =
  match m.bodies with
  | Instance { instance; _ } | Module_body { instance; _ } -> Some instance
  | Of_file | Written_in _ -> None

let owner m : Symbol.Owner.t =
  match m.bodies with
  | Instance { owner; _ } | Module_body { owner; _ } -> owner
  | Of_file -> In_file []
  | Written_in _ -> Module_type

(* What was made of the declaration at [span], and that span. Each function
   below takes it for the one kind of declaration that it is for. *)
let written_at span m =
  span
  |> Option.and_then (fun ({ start; _ } as at : Source.Span.t) ->
      Source.Offset.Map.find_opt start m.written
      |> Option.map (fun written -> (written, at)))

let written_body node m =
  match written_at (span node) m with
  | Some (Body contents, _) -> Some contents
  | Some
      ( ( Refined _ | Ascribed _ | Named_parameter _ | Declared _ | Defined _
        | Parameter _ | Module_header _ | Functor_header _ | Applied_functor _
          ),
        _ )
  | None ->
      None

let written_refinement node m =
  match written_at (span node) m with
  | Some (Refined { base; result }, at) -> Some { base; result; at }
  | Some
      ( ( Body _ | Ascribed _ | Named_parameter _ | Declared _ | Defined _
        | Parameter _ | Module_header _ | Functor_header _ | Applied_functor _
          ),
        _ )
  | None ->
      None

let written_module_with_type ~loaded decl m : module_with_type option =
  match written_at (span decl) m with
  | Some (Ascribed { base; result; implementation; at }, _) ->
      let implementation = Loaded.at implementation loaded in
      Some (Ascribed { base; result; implementation; at })
  | Some (Named_parameter { parameter; result; at }, _) ->
      Some (Named_parameter { parameter; result; at })
  | Some (Declared { base; result }, at) -> Some (Declared { base; result; at })
  | Some
      ( ( Body _ | Refined _ | Defined _ | Parameter _ | Module_header _
        | Functor_header _ | Applied_functor _ ),
        _ )
  | None ->
      None

(* It is found by the name, as the declaration itself can be [Ascribed]. *)
let written_definition ~loaded decl m =
  let name_span =
    Module_decl.name decl |> Option.map (fun (name : Token.t) -> name.span)
  in
  match written_at name_span m with
  | Some (Defined { declared; implementation; at; asked_by }, _) ->
      let implementation = Loaded.at implementation loaded in
      Some { declared; implementation; at; asked_by }
  | Some
      ( ( Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _
        | Parameter _ | Module_header _ | Functor_header _ | Applied_functor _
          ),
        _ )
  | None ->
      None

let parameter m ~seen syntax =
  match written_at (span syntax) m with
  | Some (Parameter { before; base; result }, at) ->
      Some
        {
          syntax;
          module_type = { base; result; at };
          seen = within ~around:seen before;
        }
  | Some
      ( ( Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _
        | Defined _ | Module_header _ | Functor_header _ | Applied_functor _ ),
        _ )
  | None ->
      None

let written_module decl ~seen m =
  match (Module_decl.form decl, written_at (span decl) m) with
  | ( Some (Module_with_body body),
      Some (Module_header { contents; ascription }, _) ) ->
      let names = within ~around:seen contents in
      let decls = Module_body.decls body in
      Some { ascription; body = { names; owner = owner contents; decls } }
  | _, (Some _ | None) -> None

let written_module_body decl ~seen m =
  written_module decl ~seen m
  |> Option.map (fun ({ body; _ } : module_with_body) -> body)

let rec with_modules_inside m ({ names; decls; owner = _ } as body) =
  let written_in = function
    | Decl_module decl -> written_module_body decl ~seen:names m
    | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _
    | Decl_attr _ | Decl_using _ | Decl_module_type _ | Decl_error _ ->
        None
  in
  body
  :: (List.filter_map written_in decls
     |> List.concat_map (with_modules_inside m))

let bodies_of_file decls m =
  { names = m; owner = In_file []; decls } |> with_modules_inside m

let functor_parts decl =
  match Module_decl.form decl with
  | Some (Functor_with_body { params; body }) -> (params, Some body)
  | Some (Functor_declared params) -> (params, None)
  | Some (Module_with_body _ | Module_bound _ | Module_declared) | None ->
      failwith "a functor that is not declared as one"

let written_functor decl ~seen m =
  match written_at (span decl) m with
  | Some
      ( Functor_header
          {
            functor_id;
            parameters;
            contents;
            ascription;
            defines;
            given_functors;
          },
        _ ) ->
      let params, body = functor_parts decl in
      let around = within ~around:seen parameters in
      let with_contents contents body =
        {
          names = within ~around contents;
          owner = owner_in_functor functor_id;
          decls = Module_body.decls body;
        }
      in
      Some
        {
          syntax = decl;
          functor_id;
          parameters = List.filter_map (parameter m ~seen) params;
          ascription;
          seen_by_ascription = around;
          body =
            Option.and_then
              (fun contents -> Option.map (with_contents contents) body)
              contents;
          defines;
          given_functors;
        }
  | Some
      ( ( Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _
        | Defined _ | Parameter _ | Module_header _ | Applied_functor _ ),
        _ )
  | None ->
      None

let rec functors_in ~seen decls m =
  let in_module_type ~seen = function
    | Some (Mt_body node) ->
        written_body node m
        |> Option.fold ~none:[] ~some:(fun contents ->
            functors_in
              ~seen:(within ~around:seen contents)
              (Mt_body.decls node) m)
    | Some (Mt_path _ | Mt_with _ | Mt_error _) | None -> []
  in
  let in_parameter ({ syntax; seen; _ } : parameter) =
    in_module_type ~seen (Functor_param.module_type syntax)
  in
  let in_body { names; decls; owner = _ } = functors_in ~seen:names decls m in
  let in_module decl =
    let ascription =
      Module_decl.ascription decl
      |> Option.and_then Module_ascription.module_type
    in
    match written_functor decl ~seen m with
    | None ->
        in_module_type ~seen ascription
        @ Option.fold ~none:[] ~some:in_body (written_module_body decl ~seen m)
    | Some ({ parameters; seen_by_ascription; body; _ } as functor_) ->
        (functor_ :: List.concat_map in_parameter parameters)
        @ in_module_type ~seen:seen_by_ascription ascription
        @ Option.fold ~none:[] ~some:in_body body
  in
  List.concat_map
    (function
      | Decl_module decl -> in_module decl
      | Decl_module_type decl ->
          in_module_type ~seen (Module_type_decl.module_type decl)
      | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _
      | Decl_macro _ | Decl_attr _ | Decl_using _ | Decl_error _ ->
          [])
    decls

let written_functors decls m = functors_in ~seen:m decls m

let bodies_of_functor ({ body; _ } : functor_) m =
  Option.fold body ~none:[] ~some:(with_modules_inside m)

let known_entities m =
  Names.bindings m.entities
  |> List.filter_map (function
    | name, Known entity -> Some (name, entity)
    | _, (Unknown | Unusable _) -> None)

let entities m = List.map (fun (_, entity) -> entity) (known_entities m)

let module_names (m : t) =
  Names.bindings m.modules
  |> List.filter_map (function
    | name, Known (_ : module_ place) -> Some name
    | _, (Unknown | Unusable _) -> None)

let known_module_types (m : t) =
  Names.bindings m.module_types
  |> List.filter_map (function
    | name, Known module_type -> Some (name, module_type)
    | _, (Unknown | Unusable _) -> None)

(* Which module or module type a [t] is, as a key that has an order. A module with
   braces and an instance are known by their instance, which no other has. Every
   list of headers is a module with the one id, so they go by their files. In each
   file that includes them, the names are the same and remember that file
   ([Symbol.include_by]). *)
type module_key =
  | File of Module_id.t
  | Headers of Symbol.Header_id.t list
  | Instance_of of Instance_id.t
  | Written of braces

let compare_origins (a : Symbol.Body_id.origin) (b : Symbol.Body_id.origin) =
  match (a, b) with
  | Interface, Interface | Implementation, Implementation -> 0
  | Interface, Implementation -> -1
  | Implementation, Interface -> 1

let compare_braces a b =
  match Module_id.compare a.module_id b.module_id with
  | 0 -> (
      match compare_origins a.origin b.origin with
      | 0 -> (
          match Source.Offset.compare a.span.start b.span.start with
          | 0 -> (
              match Source.Offset.compare a.span.stop b.span.stop with
              | 0 -> Option.compare Instance_id.compare a.inherited b.inherited
              | order -> order)
          | order -> order)
      | order -> order)
  | order -> order

module Module_key = struct
  type t = module_key

  let of_module m =
    match m.bodies with
    | Of_file when Module_id.equal m.id Module_id.c -> Headers m.header_files
    | Of_file -> File m.id
    | Module_body { instance; _ } | Instance { instance; _ } ->
        Instance_of instance
    | Written_in braces -> Written braces

  let compare a b =
    match (a, b) with
    | File a, File b -> Module_id.compare a b
    | Headers a, Headers b -> List.compare Symbol.Header_id.compare a b
    | Instance_of a, Instance_of b -> Instance_id.compare a b
    | Written a, Written b -> compare_braces a b
    | File _, _ -> -1
    | _, File _ -> 1
    | Headers _, _ -> -1
    | _, Headers _ -> 1
    | Instance_of _, _ -> -1
    | _, Instance_of _ -> 1

  let equal a b = compare a b = 0
end

module Module_keys = Map.Make (Module_key)

let same_declaration a b =
  Module_key.equal (Module_key.of_module a) (Module_key.of_module b)

let pairs_at ~loaded =
  List.map (fun ({ path; declared; other } : kept_pair) ->
      { path; declared; other = Loaded.at other loaded })

let place_pairs ~loaded =
  List.map (fun { path; declared; other } : kept_pair ->
      { path; declared; other = place ~loaded other })

(* The modules inside come in the order in which they are written. *)
let rec nested_pairs ~loaded path declared other =
  let nested name =
    match
      (find_module ~loaded name declared, find_module ~loaded name other)
    with
    | Some (Known (Plain declared)), Some (Known (Plain other)) ->
        Some (name, declared, other)
    | _ -> None
  in
  let inside =
    String.Set.elements declared.undefined_modules
    |> List.filter_map nested
    |> List.stable_sort (fun (_, a, _) (_, b, _) ->
        Int.compare a.first_index b.first_index)
    |> List.concat_map (fun (name, declared, other) ->
        nested_pairs ~loaded (path @ [ name ]) declared other)
  in
  { path; declared; other } :: inside

let pair_with ~loaded declared other = nested_pairs ~loaded [] declared other

let pair_instance ~loaded base result =
  pair_with ~loaded result base
  |> List.map (fun { path; declared = result; other = base } ->
      { path; declared = base; other = result })

let pair_module_types ~loaded pairs =
  let module_type_of { path; other; _ } name wanted =
    match (wanted, find_module_type name other) with
    | Known wanted, Some (Known found) when not (same_declaration wanted found)
      ->
        Some (nested_pairs ~loaded (path @ [ name ]) wanted found)
    | _ -> None
  in
  pairs
  |> List.concat_map (fun pair ->
      Names.bindings pair.declared.module_types
      |> List.filter_map (fun (name, wanted) -> module_type_of pair name wanted))

let paired_functors ~loaded ({ path; declared; other } : paired) =
  String.Set.elements declared.undefined_modules
  |> List.filter_map (fun name ->
      match
        (find_module ~loaded name declared, find_module ~loaded name other)
      with
      | Some (Known (Functor declared)), Some (Known (Functor other)) ->
          Some ({ path = path @ [ name ]; declared; other } : paired_functor)
      | _ -> None)

let parameter_name module_ =
  match owner module_ with
  | Parameter { path; _ } -> String.concat "::" path
  | In_file _ | Module _ | Module_type | Functor _ | Application _ ->
      failwith "a parameter that is not one"

let pair_parameters ~loaded ({ path; declared; other } : paired_functor) =
  let pair_parameter declared other =
    match (declared, other) with
    | Module_of { result = declared; _ }, Module_of { result = other; _ } ->
        nested_pairs ~loaded (path @ [ parameter_name declared ]) declared other
    | Reported, _ | _, Reported -> []
  in
  Iarray.map2 pair_parameter declared.takes other.takes
  |> Iarray.to_list |> List.concat

let pair_functor ~loaded
    ({ path; declared; other } as functors : paired_functor) =
  pair_parameters ~loaded functors
  @ nested_pairs ~loaded path declared.makes other.makes

let with_hidden m = Option.value m.whole ~default:m

let is_made_with m symbol =
  let { id; first_index; next_index; _ } = with_hidden m in
  Module_id.equal id (Symbol.module_id symbol)
  &&
  match Symbol.index symbol with
  | Some index -> first_index <= index && index < next_index
  | None -> false

let is_made_by_functor_of_parameter m =
  match m.bodies with
  | Instance { applied = Some { application = { functor_; _ }; _ }; _ } ->
      Symbol.Application.is_of_parameter functor_
  | Instance { applied = None; _ } | Of_file | Written_in _ | Module_body _ ->
      false

type made_by_body = Made of paired | By_functor_of_parameter of paired

(* The modules that the body of a functor makes, in braces, with a module type or by
   an application, each with the one that an application of the functor has for it.
   Those can have such modules in them. An alias of one gives the same two.
   [inside_of] says whether what a module hides is a part of it.

   An alias of a module of the functor around it, as `mine` in {!around}, is not
   made by this application. *)
let made_by_body ~loaded functor_ ~inside_of contents result : made_by_body list
    =
  let is_of_functor { bodies; _ } =
    match bodies with
    | Instance { owner = Functor { functor_ = of_; _ }; _ }
    | Module_body { owner = Functor { functor_ = of_; _ }; _ } ->
        Symbol.Application.equal_functors functor_ of_
    | Instance
        {
          owner =
            In_file _ | Module _ | Module_type | Parameter _ | Application _;
          _;
        }
    | Module_body
        {
          owner =
            In_file _ | Module _ | Module_type | Parameter _ | Application _;
          _;
        }
    | Of_file | Written_in _ ->
        false
  in
  let is_made_from declared made =
    match (declared.bodies, made.bodies) with
    | ( Instance { applied = Some { of_; _ }; instance; _ },
        Instance { applied = Some { of_ = made_of; _ }; instance = made; _ } )
      ->
        same_bodies of_ made_of && not (Instance_id.equal instance made)
    | _, Instance { applied = Some { of_; _ }; _ } ->
        same_bodies of_ declared.bodies
    | ( _,
        (Instance { applied = None; _ } | Of_file | Written_in _ | Module_body _)
      ) ->
        false
  in
  let rec pairs path contents result =
    nested_pairs ~loaded path contents result
    |> List.concat_map (fun ({ path; declared; other } as pair) ->
        Made pair :: made_inside path declared other)
  and made_inside path contents result =
    Names.bindings contents.modules
    |> List.concat_map (fun (name, entry) ->
        match (entry_at ~loaded entry, find_module ~loaded name result) with
        | Known (Plain declared), Some (Known (Plain other))
          when is_of_functor declared
               && not (String.Set.mem name contents.undefined_modules) ->
            made_as (path @ [ name ]) declared other
        | _ -> [])
  and made_as path declared other =
    let is_given_functor =
      Option.is_some other.whole && is_made_by_functor_of_parameter declared
    in
    let declared = inside_of declared and other = inside_of other in
    if is_given_functor then
      nested_pairs ~loaded path declared other
      |> List.map (fun pair -> By_functor_of_parameter pair)
    else if is_made_from declared other then pairs path declared other
    else []
  in
  pairs [] (inside_of contents) (inside_of result)

let is_name_of_parameter m =
  match m.bodies with
  | Instance { names = Of_parameter; _ } -> true
  | Instance { names = Own; _ } | Of_file | Written_in _ | Module_body _ ->
      false

let made_by_application m =
  match m.bodies with
  | Instance { applied = Some { application; _ }; _ } -> Some application
  | Instance { applied = None; _ } | Of_file | Written_in _ | Module_body _ ->
      None

let application ~loaded (application_id : Symbol.Application.t) ~contents
    ~around ~arguments ~result ~applied_again ~shown_functors ~given_functors
    ~at =
  let made_by_body = made_by_body ~loaded application_id.functor_ in
  let made, by_functors_of_parameters =
    made_by_body ~inside_of:with_hidden contents result
    |> List.partition_map (function
      | Made pair -> Left pair
      | By_functor_of_parameter pair -> Right pair)
  in
  let named_parameters, pairs =
    List.partition
      (fun ({ declared; _ } : paired) -> is_name_of_parameter declared)
      made
  in
  let shown =
    made_by_body ~inside_of:Fun.id contents result
    |> List.filter_map (function
      | Made { declared; _ } when is_name_of_parameter declared -> None
      | Made pair | By_functor_of_parameter pair -> Some pair)
  in
  {
    application_id;
    arguments;
    around;
    result = { result with given_functors; shown_functors };
    pairs = place_pairs ~loaded pairs;
    named_parameters = place_pairs ~loaded named_parameters;
    by_functors_of_parameters = place_pairs ~loaded by_functors_of_parameters;
    shown = place_pairs ~loaded shown;
    applied_again;
    at;
  }

let given_functors ({ result; _ } : application) = result.given_functors
let shown_functors ({ result; _ } : application) = result.shown_functors

let applied_functor : written -> application option = function
  | Applied_functor application -> Some application
  | Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _ | Defined _
  | Parameter _ | Module_header _ | Functor_header _ ->
      None

let written_application node m =
  written_at (span node) m
  |> Option.and_then (fun (written, _) -> applied_functor written)

let applications m =
  Source.Offset.Map.bindings m.written
  |> List.filter_map (fun (_, written) -> applied_functor written)

let defined_by_others m =
  Functor_map.bindings m.defined_by_others
  |> List.map (fun (_, defined) -> defined)

let rec applications_around : around option -> application_around list =
  function
  | None -> []
  | Some { application; made; arguments; outer; _ } ->
      { application_id = application; made; arguments }
      :: applications_around outer

let deprecated_module name m = Names.find_opt name m.deprecated_modules

let deprecated_module_type name m =
  Names.find_opt name m.deprecated_module_types

type hidden = { hidden_name : string; says : Attributes.mark }

let hidden_deprecations pairs =
  let hidden_in { path; declared; other } =
    let hidden name ~(wanted : Attributes.mark option) ~found =
      match (wanted, found) with
      | None, Some says ->
          Some { hidden_name = String.concat "::" (path @ [ name ]); says }
      | None, None | Some _, (Some _ | None) -> None
    in
    let entity (name, entry) =
      match (entry, find name other) with
      | Known { deprecated = wanted; _ }, Some (Known { deprecated = found; _ })
        ->
          hidden name ~wanted ~found
      | (Known _ | Unknown | Unusable _), _ -> None
    in
    let module_ (name, _) =
      hidden name
        ~wanted:(deprecated_module name declared)
        ~found:(deprecated_module name other)
    in
    List.filter_map entity (Names.bindings declared.entities)
    @ List.filter_map module_ (Names.bindings declared.modules)
  in
  List.concat_map hidden_in pairs

let symbol_in m symbol =
  match find (Symbol.name symbol) m with
  | Some (Known (entity : entity)) -> Some entity.symbol
  | Some (Unknown | Unusable _) | None -> None

let counterpart pairs symbol =
  pairs
  |> List.find_map (fun { declared; other; _ } ->
      match symbol_in declared symbol with
      | Some own when Symbol.equal own symbol -> symbol_in other symbol
      | Some _ | None -> None)

let rec bodies_have ~module_id bodies id =
  match (bodies, Body_id.instance id) with
  | Instance { applied = Some { application; of_ }; _ }, _ ->
      Body_id.application id
      |> Option.exists (Symbol.Application.equal application)
      && bodies_have ~module_id:application.functor_.module_id of_ id
  | _, _ when not (Module_id.equal module_id (Body_id.module_id id)) -> false
  | Of_file, _ -> true
  | ( ( Written_in { origin; span; module_id = _; inherited = _ }
      | Module_body
          { braces = { origin; span; module_id = _; inherited = _ }; _ } ),
      None ) -> (
      match Body_id.position id with
      | Written { place; start } ->
          place = Top_level origin && Source.Span.contains span start
      | C_declaration _ -> false)
  | ( ( Instance { instance; _ }
      | Written_in { inherited = Some instance; _ }
      | Module_body { braces = { inherited = Some instance; _ }; _ } ),
      Some other ) ->
      Instance_id.equal instance other
  | ( ( Written_in { inherited = None; _ }
      | Module_body { braces = { inherited = None; _ }; _ } ),
      Some _ )
  | Instance _, None ->
      false

(* The body of `outer` can have the application `inner(elem)`, where `inner` is
   written in it too. A struct of `inner` belongs to that application, though it
   is in the span of `outer`. *)
let has_body m id =
  match (m.bodies, Body_id.application id) with
  | (Written_in _ | Module_body _), Some _ -> false
  | (Written_in _ | Module_body _ | Of_file | Instance _), _ ->
      bodies_have ~module_id:m.id m.bodies id

let instance_body m id =
  match m.bodies with
  | Instance { applied = Some { application; _ }; _ } ->
      Body_id.apply id application
  | Instance { instance; owner; applied = None; names = _ } ->
      Body_id.instantiate id instance ~owner
  | Of_file | Written_in _ | Module_body _ ->
      failwith "a module type that is not an instance"

let rec aliased ~loaded m =
  match m.alias_of with
  | None -> m
  | Some { module_; _ } -> aliased ~loaded (Loaded.at module_ loaded)

(* What [aliased] gives, as far as it says which module that is. A file and C
   headers are no alias and have an id, so nothing is looked up. *)
let rec key_of_aliased m =
  match m.alias_of with
  | None -> Module_key.of_module m
  | Some { module_ = File module_id; _ } -> File module_id
  | Some { module_ = Headers { files; _ }; _ } -> Headers files
  | Some { module_ = Here m; _ } -> key_of_aliased m

let rec bodies_of_aliased m =
  match m.alias_of with
  | None -> m.bodies
  | Some { module_ = File _ | Headers _; _ } -> Of_file
  | Some { module_ = Here m; _ } -> bodies_of_aliased m

let same_aliased a b = Module_key.equal (key_of_aliased a) (key_of_aliased b)

(* Headers share one set of names, so what is not implemented is the same as
   anything else of C's by its name. *)
let same_entity a b =
  match (a, b) with
  | Known a, Known b -> (
      Symbol.equal a.symbol b.symbol
      ||
      match (a.sameness, b.sameness) with
      | Same_c_type a, Same_c_type b -> Ty.slots_agree a b
      | Same_symbol, _ | _, Same_symbol -> false)
  | Known { symbol; _ }, Unusable _ | Unusable _, Known { symbol; _ } ->
      Module_id.equal (Symbol.module_id symbol) Module_id.c
  | Unusable _, Unusable _ | Unknown, _ | _, Unknown -> true

let is_of_another_file module_id : entity entry -> bool = function
  | Known { symbol; _ } ->
      Symbol.included_by symbol
      |> Option.exists (fun file -> not (Module_id.equal file module_id))
  | Unknown | Unusable _ -> false

let entity_of_another_file module_id a b =
  if is_of_another_file module_id b then b else a

let module_of_another_file module_id a b =
  match b with
  | Known (Plain { entities; _ })
    when Names.exists
           (fun _ entity -> is_of_another_file module_id entity)
           entities ->
      b
  | Known (Plain _ | Functor _) | Unknown | Unusable _ -> a

(* `a::inner` and `b::inner` are two, also if `a` and `b` are made by `outer` with
   the same argument: each uses the variables of its own module. *)
let same_functor a b =
  let made ({ around; _ } : applicable) =
    Option.map (fun ({ made; _ } : around) -> made) around
  in
  Symbol.Application.equal_functors a.functor_ b.functor_
  && Option.equal Instance_id.equal (made a) (made b)

(* A module that is given a module type is an instance, and so another one than its
   file. *)
let same_module a b =
  match (a, b) with
  | Known (Plain a), Known (Plain b) -> same_aliased a b
  | Known (Functor a), Known (Functor b) -> same_functor a b
  | Known (Plain _), Known (Functor _) | Known (Functor _), Known (Plain _) ->
      false
  | (Known _ | Unknown | Unusable _), _ -> true

let equal_module_types = same_aliased

(* By where the module type is written, or which instance it is, as [made] keeps
   them in [Instance]. *)
module Module_type_map = struct
  type 'a t = 'a Module_types.t

  let empty = Module_types.empty
  let add m value map = Module_types.add (bodies_of_aliased m) value map
  let mem m map = Module_types.mem (bodies_of_aliased m) map
  let find_opt m map = Module_types.find_opt (bodies_of_aliased m) map
end

module Module_map = struct
  type 'a t = 'a Module_keys.t

  let empty = Module_keys.empty
  let add m value map = Module_keys.add (key_of_aliased m) value map
  let find_opt m map = Module_keys.find_opt (key_of_aliased m) map
end

let same_module_type a b =
  match (a, b) with
  | Known a, Known b -> equal_module_types a b
  | (Known _ | Unknown | Unusable _), _ -> true
