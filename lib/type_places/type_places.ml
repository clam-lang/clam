open Ast

type t = Written of Source.Span.t | By_module of Source.Span.t

let written names decl =
  match (Type_def.name decl, Option.bind (Type_def.ty decl) span) with
  | Some token, Some at -> (
      match
        Token.name token
        |> Option.and_then (fun name -> Modules.find name names)
      with
      | Some (Known { symbol; _ }) -> [ (symbol, Written at) ]
      | Some (Unknown | Unusable _) | None -> [])
  | (Some _ | None), _ -> []

(* The types in the [declared] modules of [pairs]. *)
let declared_types pairs =
  pairs
  |> List.concat_map (fun ({ declared; _ } : Modules.paired) ->
      Modules.entities declared)
  |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
      match kind with
      | Type -> Some symbol
      | Function | Variable | Constant -> None)

let by_module ~loaded ~declared ~implementation at =
  Modules.pair_with ~loaded declared implementation
  |> declared_types
  |> List.map (fun symbol -> (symbol, By_module at))

let of_module ~loaded file decl =
  let ascribed =
    match Modules.written_module_with_type ~loaded decl file with
    | Some (Ascribed { result; implementation; at; base = _ }) ->
        by_module ~loaded ~declared:result ~implementation at
    | Some (Named_parameter _ | Declared _) | None -> []
  in
  let of_interface =
    Modules.written_definition ~loaded decl file
    |> Option.fold ~none:[]
         ~some:(fun
             ({ declared; implementation; at; _ } : Modules.defined_module) ->
           by_module ~loaded ~declared ~implementation at)
  in
  ascribed @ of_interface

(* A type of a functor that the `.clmi` declares has a name there, and another one
   in the body that defines it. *)
let of_interface_functor ~loaded places ({ defines; _ } : Modules.functor_) =
  let of_definition ({ declared; shown; _ } : Modules.functor_definition) =
    let pairs = Modules.pair_with ~loaded declared shown in
    declared_types pairs
    |> List.filter_map (fun symbol ->
        Modules.counterpart pairs symbol
        |> Option.and_then (fun written -> Symbol.Map.find_opt written places)
        |> Option.map (fun place -> (symbol, place)))
  in
  Option.fold defines ~none:[] ~some:of_definition

let find_module_decl name decls =
  List.find_map
    (function
      | Decl_module decl
        when Module_decl.name decl |> Option.and_then Token.name
             |> Option.equal String.equal (Some name) ->
          Some decl
      | Decl_module _ | Decl_fn _ | Decl_var _ | Decl_type _
      | Decl_static_assert _ | Decl_macro _ | Decl_attr _ | Decl_module_type _
      | Decl_using _ | Decl_error _ ->
          None)
    decls

let is_same_module a b =
  Option.is_some (Modules.instance_id a)
  && Option.equal Symbol.Instance_id.equal (Modules.instance_id a)
       (Modules.instance_id b)

(* The braces that have what is in the module of [decl], which sees [seen]: its
   own, or those of a module that it is another name for:

     module outer { module inner = b::t; }
     module s = outer;                            *)
let body_behind ~loaded decls file decl ~seen =
  let in_braces implementation =
    Modules.bodies_of_file decls file
    |> List.find_opt (fun ({ names; _ } : Modules.body) ->
        is_same_module names implementation)
  in
  match Modules.written_module decl ~seen file with
  | Some { body; _ } -> Some body
  | None -> (
      match Modules.written_module_with_type ~loaded decl file with
      | Some (Ascribed { implementation; _ }) -> in_braces implementation
      | Some (Named_parameter _ | Declared _) -> None
      | None -> (
          match
            Module_decl.name decl |> Option.and_then Token.name
            |> Option.and_then (fun name ->
                Modules.find_module ~loaded name seen)
          with
          | Some (Known (Modules.Plain module_)) -> in_braces module_
          | Some (Known (Functor _) | Unknown | Unusable _) | None -> None))

let of_module_in_file ~loaded decls file ~path =
  let bound decl =
    match Module_decl.form decl with
    | Some (Module_bound expr) -> module_expr_span expr
    | Some
        ( Module_with_body _ | Module_declared | Functor_with_body _
        | Functor_declared _ )
    | None ->
        None
  in
  (* [at] is the place of the module that [inside] starts from. *)
  let rec innermost decl ~seen ~at = function
    | [] -> at
    | name :: inside -> (
        match body_behind ~loaded decls file decl ~seen with
        | None -> at
        | Some { names; decls; owner = _ } -> (
            match find_module_decl name decls with
            | None -> at
            | Some decl ->
                innermost decl ~seen:names
                  ~at:(Option.value ~default:at (bound decl))
                  inside))
  in
  match path with
  | [] -> None
  | name :: inside ->
      find_module_decl name decls
      |> Option.and_then (fun decl ->
          Modules.written_definition ~loaded decl file
          |> Option.map (fun ({ at; _ } : Modules.defined_module) ->
              innermost decl ~seen:file ~at inside))

(* The declaration of the module or the functor whose name is at [name_at], with
   what is in its braces. *)
let rec find_braces name_at decls =
  let in_decl decl =
    match Module_decl.form decl with
    | Some (Module_with_body body | Functor_with_body { body; _ }) ->
        let decls = Module_body.decls body in
        let is_there =
          Module_decl.name decl
          |> Option.exists (fun (name : Token.t) ->
              Source.Span.equal name.span name_at)
        in
        if is_there then Some decls else find_braces name_at decls
    | Some (Module_bound _ | Module_declared | Functor_declared _) | None ->
        None
  in
  List.find_map
    (function
      | Decl_module decl -> in_decl decl
      | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _
      | Decl_macro _ | Decl_attr _ | Decl_module_type _ | Decl_using _
      | Decl_error _ ->
          None)
    decls

type inside_braces = { at : Source.Span.t; path : string list }

let rec innermost_from decls = function
  | { path = []; _ } as here -> here
  | { path = name :: path; _ } as here -> (
      match find_module_decl name decls with
      | None -> here
      | Some decl -> (
          match Module_decl.form decl with
          | Some (Module_bound expr) ->
              module_expr_span expr
              |> Option.fold ~none:here ~some:(fun at -> { at; path })
          | Some (Module_with_body body) ->
              let at =
                Module_decl.name decl
                |> Option.fold ~none:here.at ~some:(fun (name : Token.t) ->
                    name.span)
              in
              innermost_from (Module_body.decls body) { at; path }
          | Some (Module_declared | Functor_with_body _ | Functor_declared _)
          | None ->
              here))

let in_braces decls ~at ~path =
  let here = { at; path } in
  find_braces at decls
  |> Option.fold ~none:here ~some:(fun decls -> innermost_from decls here)

let in_file ~loaded decls file =
  let in_body ({ names; decls; owner = _ } : Modules.body) =
    List.concat_map
      (function
        | Decl_type decl -> written names decl
        | Decl_module decl -> of_module ~loaded file decl
        | Decl_fn _ | Decl_var _ | Decl_static_assert _ | Decl_macro _
        | Decl_attr _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
            [])
      decls
  in
  let functors = Modules.written_functors decls file in
  let places =
    Modules.bodies_of_file decls file
    @ List.concat_map
        (fun functor_ -> Modules.bodies_of_functor functor_ file)
        functors
    |> List.concat_map in_body |> Symbol.Map.of_list
  in
  List.concat_map (of_interface_functor ~loaded places) functors
  |> List.fold ~init:places (fun places (symbol, place) ->
      Symbol.Map.add symbol place places)
