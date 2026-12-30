open Ast
module Names = String.Map

type given = { by : string; at : Source.Span.t }

type t = {
  for_modules : given Names.t;
  for_module_types : given Names.t;
  around : t option;
}

let empty =
  { for_modules = Names.empty; for_module_types = Names.empty; around = None }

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
        Names.add name { by = name; at = token.span } names
    | Some _ | None -> names
  in
  decls |> List.map names_given
  |> List.fold ~init:empty
       (fun
         ({ for_modules; for_module_types; _ } as first_named)
         (modules, module_types)
       ->
         {
           first_named with
           for_modules = List.fold ~init:for_modules add modules;
           for_module_types = List.fold ~init:for_module_types add module_types;
         })

let with_aliases_of name aliases t =
  let add for_modules alias =
    match Names.find_opt name for_modules with
    | Some given when not (Names.mem alias for_modules) ->
        Names.add alias given for_modules
    | Some _ | None -> for_modules
  in
  { t with for_modules = List.fold ~init:t.for_modules add aliases }

let within ~around t = { t with around = Some around }
