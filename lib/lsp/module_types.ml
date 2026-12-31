open Ast

type t = { file : Driver.file; name : Token.t; declares : Modules.t }

let known name names =
  match Modules.find_module_type name names with
  | Some (Known declares) -> Some declares
  | Some (Unknown | Not_implemented _) | None -> None

let written file names decl =
  match (Module_type_decl.name decl, Module_type_decl.module_type decl) with
  | Some token, Some (Mt_body _ | Mt_with _) ->
      Token.name token
      |> Option.and_then (fun name -> known name names)
      |> Option.map (fun declares -> { file; name = token; declares })
      |> Option.to_list
  | _, Some (Mt_path _ | Mt_error _) | None, _ | _, None -> []

let rec of_decl (file : Driver.file) names = function
  | Decl_module_type decl ->
      written file names decl
      @ inside_module_type file (Module_type_decl.module_type decl)
  | Decl_module decl ->
      Module_decl.ascription decl
      |> Option.and_then Module_ascription.module_type
      |> inside_module_type file
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and inside_module_type file = function
  | Some (Mt_body body) ->
      Modules.written_body body file.names
      |> Option.fold ~none:[] ~some:(fun names ->
          List.concat_map (of_decl file names) (Mt_body.decls body))
  | Some (Mt_with _ | Mt_path _ | Mt_error _) | None -> []

let in_file ({ names; tree; _ } as file : Driver.file) =
  let decls = File.decls tree in
  let of_body ({ names; decls; owner = _ } : Modules.body) =
    List.concat_map (of_decl file names) decls
  in
  let of_functor functor_ =
    Modules.bodies_of_functor functor_ names |> List.concat_map of_body
  in
  List.concat_map of_body (Modules.bodies_of_file decls names)
  @ List.concat_map of_functor (Modules.written_functors decls names)

let written_as files instances ~name declares =
  let all = List.concat_map in_file files in
  let rec find declares =
    let is_it other = Modules.equal_module_types declares other.declares in
    match List.find_opt is_it all with
    | Some _ as found -> found
    | None ->
        let in_base ({ module_; origin; _ } : Instances.t) =
          match (known name module_, origin) with
          | Some made, From base when Modules.equal_module_types declares made
            ->
              known name base
              |> Option.and_then (fun of_base ->
                  if Modules.equal_module_types of_base declares then None
                  else Some of_base)
          | (Some _ | None), (From _ | Second_name_of_argument _ | In_braces) ->
              None
        in
        List.find_map in_base instances |> Option.and_then find
  in
  find declares
