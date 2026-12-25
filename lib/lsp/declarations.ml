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

let in_file (file : Driver.file) =
  File.decls file.tree |> List.concat_map names
  |> List.filter_map (fun token ->
      symbol file.names token |> Option.map (fun symbol -> (symbol, token)))
