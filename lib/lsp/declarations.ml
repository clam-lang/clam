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

(* What [decls] declare, in a file or in the body of a functor, whose names are
   [seen]. The functors are those of the file, so they are found in [file]. *)
let rec declared file seen decls =
  let own =
    List.concat_map names decls
    |> List.filter_map (fun token ->
        symbol seen token |> Option.map (fun symbol -> (symbol, token)))
  in
  let in_functor = function
    | Decl_module decl ->
        Modules.written_functor decl file
        |> Option.fold ~none:[]
             ~some:(fun ({ names; decls; _ } : Modules.functor_) ->
               declared file names decls)
    | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
    | Decl_attr _ | Decl_module_type _ | Decl_using _ | Decl_error _ ->
        []
  in
  own @ List.concat_map in_functor decls

let in_file (file : Driver.file) =
  declared file.names file.names (File.decls file.tree)
