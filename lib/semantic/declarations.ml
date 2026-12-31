open Ast

let enumerators ty =
  Option.fold ~none:[] ~some:Type.enumerators ty
  |> List.filter_map Enumerator.name

let names = function
  | Decl_fn decl -> Option.to_list (Fn_decl.name decl)
  | Decl_var decl ->
      enumerators (Var_decl.ty decl)
      @ List.filter_map Variable.name (Var_decl.variables decl)
  | Decl_type decl ->
      Option.to_list (Type_def.name decl) @ enumerators (Type_def.ty decl)
  | Decl_static_assert _ | Decl_macro _ | Decl_attr _ | Decl_module _
  | Decl_module_type _ | Decl_using _ | Decl_error _ ->
      []

let symbol names token : Symbol.t option =
  match
    Token.name token |> Option.and_then (fun name -> Modules.find name names)
  with
  | Some (Known { symbol; _ }) -> Some symbol
  | Some (Unknown | Not_implemented _) | None -> None

(* What [decls] declare, in a file, a module type or the body of a functor,
   whose names are [seen]. What a module type or a functor made is asked of
   [file], which they are written in. *)
let rec declared file seen decls =
  let own =
    List.concat_map names decls
    |> List.filter_map (fun token ->
        symbol seen token |> Option.map (fun symbol -> (symbol, token)))
  in
  own @ List.concat_map (inside file) decls

and inside file = function
  | Decl_module decl ->
      let ascription =
        Module_decl.ascription decl
        |> Option.and_then Module_ascription.module_type
      in
      in_module_type file ascription
  | Decl_module_type decl ->
      in_module_type file (Module_type_decl.module_type decl)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and in_module_type file = function
  | Some (Mt_body body) ->
      Modules.written_body body file
      |> Option.fold ~none:[] ~some:(fun contents ->
          declared file contents (Mt_body.decls body))
  | Some (Mt_with _ | Mt_path _ | Mt_error _) | None -> []

let in_parameters file ({ parameters; _ } : Modules.functor_) =
  let in_parameter ({ syntax; _ } : Modules.parameter) =
    in_module_type file (Functor_param.module_type syntax)
  in
  List.concat_map in_parameter parameters

let in_file ({ names; tree; _ } : Driver.file) =
  let decls = File.decls tree in
  let in_body ({ names = seen; decls; owner = _ } : Modules.body) =
    declared names seen decls
  in
  let in_functor functor_ =
    in_parameters names functor_
    @ List.concat_map in_body (Modules.bodies_of_functor functor_ names)
  in
  List.concat_map in_body (Modules.bodies_of_file decls names)
  @ List.concat_map in_functor (Modules.written_functors decls names)
