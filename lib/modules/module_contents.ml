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

let entry_of name m names =
  match (Names.find_opt name names, m.other_names) with
  | (Some _ as entry), _ -> entry
  | None, Not_known -> Some Unknown
  | None, Not_declared -> None

let find name m = entry_of name m m.entities
let find_module name m = entry_of name m m.modules
let find_module_type name m = entry_of name m m.module_types
let within ~around (m : t) = { m with around = Some around }
let next_index m = m.next_index

let instance_id m =
  match m.bodies with
  | Instance { instance; _ } -> Some instance
  | Of_file | Written_in _ -> None

let owner m : Symbol.Owner.t =
  match m.bodies with
  | Instance { owner; _ } -> owner
  | Of_file -> File
  | Written_in _ -> Module_type

(* What was made of the declaration at [span], and that span. Each function
   below takes it for the one kind of declaration that it is for. *)
let written_at span m =
  span
  |> Option.and_then (fun ({ start; _ } as at : Source.Span.t) ->
      Offsets.find_opt start m.written
      |> Option.map (fun written -> (written, at)))

let written_body node m =
  match written_at (span node) m with
  | Some (Body contents, _) -> Some contents
  | Some
      ( ( Refined _ | Ascribed _ | Named_parameter _ | Declared _ | Defined _
        | Parameter _ | Functor_header _ | Applied_functor _ ),
        _ )
  | None ->
      None

let written_refinement node m =
  match written_at (span node) m with
  | Some (Refined { base; result }, at) -> Some { base; result; at }
  | Some
      ( ( Body _ | Ascribed _ | Named_parameter _ | Declared _ | Defined _
        | Parameter _ | Functor_header _ | Applied_functor _ ),
        _ )
  | None ->
      None

let written_module_with_type decl m : module_with_type option =
  match written_at (span decl) m with
  | Some (Ascribed { base; result; implementation; at }, _) ->
      Some (Ascribed { base; result; implementation; at })
  | Some (Named_parameter { parameter; result; at }, _) ->
      Some (Named_parameter { parameter; result; at })
  | Some (Declared { base; result }, at) -> Some (Declared { base; result; at })
  | Some
      ( ( Body _ | Refined _ | Defined _ | Parameter _ | Functor_header _
        | Applied_functor _ ),
        _ )
  | None ->
      None

(* It is found by the name, as the declaration itself can be [Ascribed]. *)
let written_definition decl m =
  let name_span =
    Module_decl.name decl |> Option.map (fun (name : Token.t) -> name.span)
  in
  match written_at name_span m with
  | Some (Defined { declared; implementation; at }, _) ->
      Some { declared; implementation; at }
  | Some
      ( ( Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _
        | Parameter _ | Functor_header _ | Applied_functor _ ),
        _ )
  | None ->
      None

let parameter m ~around syntax =
  match written_at (span syntax) m with
  | Some (Parameter { before; base; result }, at) ->
      Some
        {
          syntax;
          module_type = { base; result; at };
          seen = within ~around before;
        }
  | Some
      ( ( Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _
        | Defined _ | Functor_header _ | Applied_functor _ ),
        _ )
  | None ->
      None

let functor_parts decl =
  match Module_decl.form decl with
  | Some (Functor_with_body { params; body }) -> (params, Some body)
  | Some (Functor_declared params) -> (params, None)
  | Some (Module_with_body _ | Module_bound _ | Module_declared) | None ->
      failwith "a functor that is not declared as one"

let written_functor decl ~around:seen m =
  match written_at (span decl) m with
  | Some
      ( Functor_header { functor_id; parameters; contents; ascription; defines },
        _ ) ->
      let params, body = functor_parts decl in
      let around = within ~around:seen parameters in
      let with_contents contents body =
        { names = within ~around contents; decls = Module_body.decls body }
      in
      Some
        {
          syntax = decl;
          functor_id;
          owner = Functor { functor_ = functor_id; path = [] };
          parameters = List.filter_map (parameter m ~around:seen) params;
          ascription;
          seen_by_ascription = around;
          body =
            Option.and_then
              (fun contents -> Option.map (with_contents contents) body)
              contents;
          defines;
        }
  | Some
      ( ( Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _
        | Defined _ | Parameter _ | Applied_functor _ ),
        _ )
  | None ->
      None

let written_functors decls m =
  let rec written around = function
    | Decl_module decl ->
        written_functor decl ~around m
        |> Option.fold ~none:[] ~some:(fun functor_ ->
            functor_ :: inside functor_)
    | Decl_type _ | Decl_var _ | Decl_fn _ | Decl_static_assert _ | Decl_macro _
    | Decl_attr _ | Decl_using _ | Decl_module_type _ | Decl_error _ ->
        []
  and inside { body; _ } =
    body
    |> Option.fold ~none:[] ~some:(fun ({ names; decls } : functor_body) ->
        List.concat_map (written names) decls)
  in
  List.concat_map (written m) decls

let entities m =
  Names.bindings m.entities
  |> List.filter_map (function
    | _, Known entity -> Some entity
    | _, (Unknown | Not_implemented _) -> None)

let known_module_types (m : t) =
  Names.bindings m.module_types
  |> List.filter_map (function
    | name, Known module_type -> Some (name, module_type)
    | _, (Unknown | Not_implemented _) -> None)

(* The modules inside come in the order in which they are written. *)
let rec nested_pairs path declared other =
  let nested name =
    match (find_module name declared, find_module name other) with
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
        nested_pairs (path @ [ name ]) declared other)
  in
  { path; declared; other } :: inside

let pair_with declared other = nested_pairs [] declared other

let pair_instance base result =
  pair_with result base
  |> List.map (fun { path; declared = result; other = base } ->
      { path; declared = base; other = result })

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

(* The modules that the body of a functor makes, with a module type or by an
   application, each with the one that an application of the functor has for it.
   Those can have such modules in them. An alias of one gives the same two. The
   second list has those that are a name for a parameter.

   An alias of a module of the functor around it, as `mine` in {!around}, is not
   made by this application. *)
let pairs_of_application functor_ contents result =
  let is_of_functor { bodies; _ } =
    match bodies with
    | Instance { owner = Functor { functor_ = of_; _ }; _ } ->
        Symbol.Application.equal_functors functor_ of_
    | Instance
        {
          owner = File | Module _ | Module_type | Parameter _ | Application _;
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
        of_ = made_of && not (Instance_id.equal instance made)
    | _, Instance { applied = Some { of_; _ }; _ } -> of_ = declared.bodies
    | _, (Instance { applied = None; _ } | Of_file | Written_in _) -> false
  in
  let rec pairs path contents result =
    nested_pairs path contents result
    |> List.concat_map (fun ({ path; declared; other } as pair) ->
        pair :: made_inside path declared other)
  and made_inside path contents result =
    Names.bindings contents.modules
    |> List.concat_map (fun (name, entry) ->
        match (entry, find_module name result) with
        | Known (Plain declared), Some (Known (Plain other))
          when is_of_functor declared
               && is_made_from declared other
               && not (String.Set.mem name contents.undefined_modules) ->
            pairs (path @ [ name ]) declared other
        | _ -> [])
  in
  pairs [] contents result
  |> List.partition (fun ({ declared; _ } : paired) ->
      match declared.bodies with
      | Instance { names = Of_parameter; _ } -> false
      | Instance { names = Own; _ } | Of_file | Written_in _ -> true)

let applied_functor : written -> application option = function
  | Applied_functor { arguments; contents; around; result; at } -> (
      match result.bodies with
      | Instance { applied = Some { application = application_id; _ }; _ } ->
          let pairs, named_parameters =
            pairs_of_application application_id.functor_ contents result
          in
          Some
            {
              application_id;
              arguments;
              around;
              result;
              pairs;
              named_parameters;
              at;
            }
      | Instance { applied = None; _ } | Of_file | Written_in _ ->
          failwith "an application whose result is of none")
  | Body _ | Refined _ | Ascribed _ | Named_parameter _ | Declared _ | Defined _
  | Parameter _ | Functor_header _ ->
      None

let made_by_application m =
  match m.bodies with
  | Instance { applied = Some { application; _ }; _ } -> Some application
  | Instance { applied = None; _ } | Of_file | Written_in _ -> None

let written_application node m =
  written_at (span node) m
  |> Option.and_then (fun (written, _) -> applied_functor written)

let applications m =
  Offsets.bindings m.written
  |> List.filter_map (fun (_, written) -> applied_functor written)

let applications_around ({ around; _ } : application) =
  let rec from : around option -> application_around list = function
    | None -> []
    | Some { made; arguments; outer; _ } -> { made; arguments } :: from outer
  in
  from around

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

let rec bodies_have ~module_id bodies id =
  match (bodies, Body_id.instance id) with
  | Instance { applied = Some { application; of_ }; _ }, _ ->
      Body_id.application id
      |> Option.exists (Symbol.Application.equal application)
      && bodies_have ~module_id:application.functor_.module_id of_ id
  | _, _ when not (Module_id.equal module_id (Body_id.module_id id)) -> false
  | Of_file, _ -> true
  | Written_in { origin; span; inherited = _ }, None ->
      let start = Body_id.start id in
      Body_id.place id = Top_level origin
      && span.start <= start && start < span.stop
  | Instance { instance; _ }, Some other
  | Written_in { inherited = Some instance; _ }, Some other ->
      Instance_id.equal instance other
  | Written_in { inherited = None; _ }, Some _ | Instance _, None -> false

(* The body of `outer` can have the application `inner(elem)`, where `inner` is
   written in it too. A struct of `inner` belongs to that application, though it
   is in the span of `outer`. *)
let has_body m id =
  match (m.bodies, Body_id.application id) with
  | Written_in _, Some _ -> false
  | (Written_in _ | Of_file | Instance _), _ ->
      bodies_have ~module_id:m.id m.bodies id

let instance_body m id =
  match m.bodies with
  | Instance { applied = Some { application; _ }; _ } ->
      Body_id.apply id application
  | Instance { instance; owner; applied = None; names = _ } ->
      Body_id.instantiate id instance ~owner
  | Of_file | Written_in _ -> failwith "a module type that is not an instance"

let rec aliased m =
  match m.alias_of with None -> m | Some { module_; _ } -> aliased module_

(* Headers share one set of names, so what is not implemented is the same as
   anything else of C's by its name. *)
let same_entity a b =
  match (a, b) with
  | Known a, Known b -> Symbol.equal a.symbol b.symbol
  | Known { symbol; _ }, Not_implemented _
  | Not_implemented _, Known { symbol; _ } ->
      Module_id.equal (Symbol.module_id symbol) Module_id.c
  | Not_implemented _, Not_implemented _ | Unknown, _ | _, Unknown -> true

(* `a::inner` and `b::inner` are two, also if `a` and `b` are made by `outer` with
   the same argument: each uses the variables of its own module. *)
let same_functor a b =
  let made ({ around; _ } : applicable) =
    Option.map (fun ({ made; _ } : around) -> made) around
  in
  Symbol.Application.equal_functors a.functor_ b.functor_
  && Option.equal Instance_id.equal (made a) (made b)

(* Every list of headers is a module with the one id, and one that is given a
   module type has that of its file. *)
let same_module a b =
  match (a, b) with
  | Known (Plain a), Known (Plain b) -> (
      let a = aliased a and b = aliased b in
      a == b
      ||
      match (a.bodies, b.bodies) with
      | Of_file, Of_file ->
          Module_id.equal a.id b.id && not (Module_id.equal a.id Module_id.c)
      | (Of_file | Instance _ | Written_in _), _ -> false)
  | Known (Functor a), Known (Functor b) -> same_functor a b
  | Known (Plain _), Known (Functor _) | Known (Functor _), Known (Plain _) ->
      false
  | (Known _ | Unknown | Not_implemented _), _ -> true

(* Each is made where it is declared, and shared by all who name it. *)
let same_module_type a b =
  match (a, b) with
  | Known a, Known b -> aliased a == aliased b
  | (Known _ | Unknown | Not_implemented _), _ -> true
