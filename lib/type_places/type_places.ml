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
      | Some (Unknown | Not_implemented _) | None -> [])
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

let by_module ~declared ~implementation at =
  Modules.pair_with declared implementation
  |> declared_types
  |> List.map (fun symbol -> (symbol, By_module at))

let of_module file decl =
  let ascribed =
    match Modules.written_module_with_type decl file with
    | Some (Ascribed { result; implementation; at; base = _ }) ->
        by_module ~declared:result ~implementation at
    | Some (Named_parameter _ | Declared _) | None -> []
  in
  let of_interface =
    Modules.written_definition decl file
    |> Option.fold ~none:[]
         ~some:(fun
             ({ declared; implementation; at; _ } : Modules.defined_module) ->
           by_module ~declared ~implementation at)
  in
  ascribed @ of_interface

(* A type of a functor that the `.clmi` declares has a name there, and another one
   in the body that defines it. *)
let of_interface_functor places ({ defines; _ } : Modules.functor_) =
  let of_definition ({ declared; shown; _ } : Modules.functor_definition) =
    let pairs = Modules.pair_with declared shown in
    declared_types pairs
    |> List.filter_map (fun symbol ->
        Modules.counterpart pairs symbol
        |> Option.and_then (fun written -> Symbol.Map.find_opt written places)
        |> Option.map (fun place -> (symbol, place)))
  in
  Option.fold defines ~none:[] ~some:of_definition

let in_file decls file =
  let in_body ({ names; decls; owner = _ } : Modules.body) =
    List.concat_map
      (function
        | Decl_type decl -> written names decl
        | Decl_module decl -> of_module file decl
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
  List.concat_map (of_interface_functor places) functors
  |> List.fold ~init:places (fun places (symbol, place) ->
      Symbol.Map.add symbol place places)
