open Ast

type t = {
  file : Driver.file;
  name : Token.t option;
  made : Modules.instantiated;
  functors : Modules.paired_functor list;
}

(* The instance called [name], and each module in it, which has no name of its
   own here. So have the parameters and the results of the functors in them. *)
let rec of_pairs file name at pairs =
  let of_functors pair =
    Modules.paired_functors pair
    |> List.concat_map (fun functors ->
        Modules.pair_functor functors |> of_pairs file None at)
  in
  pairs
  |> List.concat_map
       (fun
         ({ path; declared = base; other = result } as pair : Modules.paired) ->
         let name = if List.is_empty path then name else None in
         {
           file;
           name;
           made = { base; result; at };
           functors = Modules.paired_functors pair;
         }
         :: of_functors pair)

(* `s` and `s::order` for `module s : S = a;`, where `S` declares `order`. *)
let with_modules_inside file name ({ base; result; at } : Modules.instantiated)
    =
  Modules.pair_instance base result |> of_pairs file name at

(* `u::pick` for `module u = use(coll);`, if the body of `use` has `module pick =
   c::sorted;`, and each functor in what that makes. *)
let rec of_shown_functor file at
    ({ of_parameter; in_result; inside; _ } : Modules.shown_functor) =
  {
    file;
    name = None;
    made = { base = of_parameter.makes; result = in_result.makes; at };
    functors = [ { path = []; declared = of_parameter; other = in_result } ];
  }
  :: List.concat_map (of_shown_functor file at) inside

(* What a functor makes, and each module in that which has a module type. *)
let of_application (file : Driver.file) name node =
  match Modules.written_application node file.names with
  | None -> []
  | Some ({ shown; named_parameters; at; _ } as application) ->
      of_pairs file name at (shown @ named_parameters)
      @ List.concat_map (of_shown_functor file at)
          (Modules.shown_functors application)

let rec of_decl (file : Driver.file) = function
  | Decl_module decl ->
      let name = Module_decl.name decl in
      let with_type =
        match Modules.written_module_with_type decl file.names with
        | Some (Ascribed { base; result; at; implementation = _ }) ->
            with_modules_inside file name { base; result; at }
        | Some (Named_parameter { parameter = base; result; at }) ->
            with_modules_inside file name { base; result; at }
        | Some (Declared made) -> with_modules_inside file name made
        | None -> []
      in
      let applied =
        match Module_decl.form decl with
        | Some (Module_bound (Me_apply node)) -> of_application file name node
        | Some
            ( Module_bound (Me_path _ | Me_macro _ | Me_switch _ | Me_error _)
            | Module_with_body _ | Functor_with_body _ | Functor_declared _
            | Module_declared )
        | None ->
            []
      in
      let ascription =
        Module_decl.ascription decl
        |> Option.and_then Module_ascription.module_type
      in
      of_module_type file ascription @ applied @ with_type
  | Decl_module_type decl ->
      of_module_type file (Module_type_decl.module_type decl)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and of_module_type (file : Driver.file) = function
  | Some (Mt_with node) ->
      Modules.written_refinement node file.names
      |> Option.fold ~none:[] ~some:(with_modules_inside file None)
  | Some (Mt_body body) -> List.concat_map (of_decl file) (Mt_body.decls body)
  | Some (Mt_path _ | Mt_error _) | None -> []

let of_functor (file : Driver.file)
    ({ parameters; ascription; body; _ } : Modules.functor_) =
  let of_parameter ({ syntax; module_type; _ } : Modules.parameter) =
    of_module_type file (Functor_param.module_type syntax)
    @ with_modules_inside file (Functor_param.name syntax) module_type
  in
  let of_ascription (ascription : Modules.ascription) =
    let instances base at =
      List.concat_map (fun result ->
          with_modules_inside file None { base; result; at })
    in
    match ascription with
    | Without_body { base; result; at } -> instances base at [ result ]
    | With_body { base; inherited; result; at } ->
        instances base at (inherited :: Option.to_list result)
    | Of_interface { declared; inherited; arguments = _; at }
    | Of_declaration { declared; inherited; at } ->
        instances declared at [ inherited ]
  in
  let of_body ({ decls; _ } : Modules.body) =
    List.concat_map (of_decl file) decls
  in
  List.concat_map of_parameter parameters
  @ Option.fold ~none:[] ~some:of_ascription ascription
  @ Option.fold ~none:[] ~some:of_body body

let in_files files =
  let in_file (file : Driver.file) =
    let decls = File.decls file.tree in
    List.concat_map (of_decl file) decls
    @ List.concat_map (of_functor file)
        (Modules.written_functors decls file.names)
  in
  List.concat_map in_file files

let rec declared_as instances symbol =
  let in_base { made = { base; result; at = _ }; _ } =
    Modules.counterpart (Modules.pair_with result base) symbol
  in
  match List.find_map in_base instances with
  | Some declared when not (Symbol.equal declared symbol) ->
      declared_as instances declared
  | Some _ | None -> symbol

let rec functor_declared_as instances functor_ =
  let in_base { functors; _ } =
    functors
    |> List.find_map (fun ({ declared; other; _ } : Modules.paired_functor) ->
        if Symbol.Application.equal_functors other.functor_ functor_ then
          Some declared.functor_
        else None)
  in
  match List.find_map in_base instances with
  | Some declared when not (Symbol.Application.equal_functors declared functor_)
    ->
      functor_declared_as instances declared
  | Some _ | None -> functor_

let rec place_of instances module_ =
  let is_made id { made; _ } =
    Modules.instance_id made.result
    |> Option.exists (Symbol.Instance_id.equal id)
  in
  let made =
    Modules.instance_id module_
    |> Option.and_then (fun id -> List.find_opt (is_made id) instances)
  in
  match made with
  | Some { file; name = Some name; _ } -> Some (file, name)
  | Some { name = None; made = { base; _ }; _ } -> place_of instances base
  | None -> None
