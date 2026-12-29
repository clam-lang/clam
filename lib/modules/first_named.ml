open Ast
module Names = String.Map

type t = {
  for_modules : Source.Span.t Names.t;
  for_module_types : Source.Span.t Names.t;
}

let empty = { for_modules = Names.empty; for_module_types = Names.empty }

let names_of_using decl =
  match Using_decl.form decl with
  | Some (Using_name path) -> (
      match List.rev (Path.segments path) with
      | last :: _ -> [ last ]
      | [] -> [])
  | Some (Using_names { names; _ }) -> names
  | Some (Using_module _) | None -> []

(* For modules, and for module types. A name given by a [using] can be either. *)
let names_given = function
  | Decl_module decl -> (Option.to_list (Module_decl.name decl), [])
  | Decl_module_type decl -> ([], Option.to_list (Module_type_decl.name decl))
  | Decl_using decl ->
      let names = names_of_using decl in
      (names, names)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_error _ ->
      ([], [])

let of_declarations decls =
  let add names (token : Token.t) =
    match Token.name token with
    | Some name when not (Names.mem name names) ->
        Names.add name token.span names
    | Some _ | None -> names
  in
  decls |> List.map names_given
  |> List.fold ~init:empty
       (fun { for_modules; for_module_types } (modules, module_types) ->
         {
           for_modules = List.fold ~init:for_modules add modules;
           for_module_types = List.fold ~init:for_module_types add module_types;
         })

let hide ~inner ~outer =
  let first _ inner _ = Some inner in
  {
    for_modules = Names.union first inner.for_modules outer.for_modules;
    for_module_types =
      Names.union first inner.for_module_types outer.for_module_types;
  }
