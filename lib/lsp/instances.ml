open Ast

type t = { name : Token.t option; made : Modules.instantiated }

let rec of_decl file = function
  | Decl_module decl ->
      let name = Module_decl.name decl in
      let with_type =
        match Modules.written_module_with_type decl file with
        | Some (Ascribed { base; result; at; implementation = _ }) ->
            [ { name; made = { base; result; at } } ]
        | Some (Declared made) -> [ { name; made } ]
        | None -> []
      in
      let ascription =
        Module_decl.ascription decl
        |> Option.and_then Module_ascription.module_type
      in
      of_module_type file ascription @ with_type @ of_functor file decl
  | Decl_module_type decl ->
      of_module_type file (Module_type_decl.module_type decl)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and of_module_type file = function
  | Some (Mt_with node) ->
      Modules.written_refinement node file
      |> Option.map (fun made -> { name = None; made })
      |> Option.to_list
  | Some (Mt_body body) -> List.concat_map (of_decl file) (Mt_body.decls body)
  | Some (Mt_path _ | Mt_error _) | None -> []

and of_functor file decl =
  let of_parameter ({ syntax; module_type; seen = _ } : Modules.parameter) =
    of_module_type file (Functor_param.module_type syntax)
    @ [ { name = Functor_param.name syntax; made = module_type } ]
  in
  match Modules.written_functor decl file with
  | Some { parameters; decls; names = _; owner = _ } ->
      List.concat_map of_parameter parameters
      @ List.concat_map (of_decl file) decls
  | None -> []

let in_file (file : Driver.file) =
  List.concat_map (of_decl file.names) (File.decls file.tree)

let rec declared_as instances symbol =
  let in_base { made = { base; result; at = _ }; _ } =
    Modules.counterpart (Modules.pair_with result base) symbol
  in
  match List.find_map in_base instances with
  | Some declared when not (Symbol.equal declared symbol) ->
      declared_as instances declared
  | Some _ | None -> symbol

let name_of instances module_ =
  let is_made id { name; made } =
    match Modules.instance_id made.result with
    | Some other when Symbol.Instance_id.equal id other -> name
    | Some _ | None -> None
  in
  Modules.instance_id module_
  |> Option.and_then (fun id -> List.find_map (is_made id) instances)
