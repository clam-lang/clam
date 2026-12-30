open Ast

type origin = From of Modules.t | In_braces

type t = {
  file : Driver.file;
  name : Token.t option;
  module_ : Modules.t;
  origin : origin;
  functors : Modules.paired_functor list;
}

(* The instance called [name], and each module in it, which has no name of its
   own here. So have the parameters and the results of the functors in them. *)
let rec of_pairs file name pairs =
  let of_functors pair =
    Modules.paired_functors pair
    |> List.concat_map (fun functors ->
        Modules.pair_functor functors |> of_pairs file None)
  in
  pairs
  |> List.concat_map
       (fun
         ({ path; declared = base; other = module_ } as pair : Modules.paired)
       ->
         let name = if List.is_empty path then name else None in
         {
           file;
           name;
           module_;
           origin = From base;
           functors = Modules.paired_functors pair;
         }
         :: of_functors pair)

(* `s` and `s::order` for `module s : S = a;`, where `S` declares `order`. *)
let with_modules_inside file name
    ({ base; result; at = _ } : Modules.instantiated) =
  Modules.pair_instance base result |> of_pairs file name

(* `u::pick` for `module u = use(coll);`, if the body of `use` has `module pick =
   c::sorted;`, and each functor in what that makes. *)
let rec of_shown_functor file
    ({ of_parameter; in_result; inside; _ } : Modules.shown_functor) =
  {
    file;
    name = None;
    module_ = in_result.makes;
    origin = From of_parameter.makes;
    functors = [ { path = []; declared = of_parameter; other = in_result } ];
  }
  :: List.concat_map (of_shown_functor file) inside

(* What a functor makes, and each module in that which has a module type. *)
let of_application (file : Driver.file) name node =
  match Modules.written_application node file.names with
  | None -> []
  | Some ({ shown; named_parameters; _ } as application) ->
      of_pairs file name (shown @ named_parameters)
      @ List.concat_map (of_shown_functor file)
          (Modules.shown_functors application)

(* What the module type of a body makes: an instance for the users, which can have
   a name, and the one that the body starts from. *)
let of_ascription file name : Modules.ascription -> t list = function
  | Without_body { base; result; at } ->
      with_modules_inside file name { base; result; at }
  | With_body { base; inherited; result; at } ->
      with_modules_inside file None { base; result = inherited; at }
      @ Option.fold result ~none:[] ~some:(fun result ->
          with_modules_inside file name { base; result; at })
  | Of_interface { declared; inherited; arguments = _; at }
  | Of_declaration { declared; inherited; at } ->
      with_modules_inside file None { base = declared; result = inherited; at }

(* `module name { ... }` or `module name : S { ... }`. *)
let of_module_with_body file name
    ({ ascription; body = { names; _ } } : Modules.module_with_body) =
  { file; name; module_ = names; origin = In_braces; functors = [] }
  :: Option.fold ascription ~none:[] ~some:(of_ascription file name)

let rec of_decl (file : Driver.file) ~around = function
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
      let made =
        match Module_decl.form decl with
        | Some (Module_bound (Me_apply node)) -> of_application file name node
        | Some (Module_with_body _) ->
            Modules.written_module decl ~seen:around file.names
            |> Option.fold ~none:[] ~some:(of_module_with_body file name)
        | Some
            ( Module_bound (Me_path _ | Me_macro _ | Me_switch _ | Me_error _)
            | Functor_with_body _ | Functor_declared _ | Module_declared )
        | None ->
            []
      in
      let ascription =
        Module_decl.ascription decl
        |> Option.and_then Module_ascription.module_type
      in
      of_module_type file ~around ascription @ made @ with_type
  | Decl_module_type decl ->
      of_module_type file ~around (Module_type_decl.module_type decl)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and of_module_type (file : Driver.file) ~around = function
  | Some (Mt_with node) ->
      Modules.written_refinement node file.names
      |> Option.fold ~none:[] ~some:(with_modules_inside file None)
  | Some (Mt_body body) ->
      List.concat_map (of_decl file ~around) (Mt_body.decls body)
  | Some (Mt_path _ | Mt_error _) | None -> []

let of_body file ({ names; decls; owner = _ } : Modules.body) =
  List.concat_map (of_decl file ~around:names) decls

let of_functor (file : Driver.file)
    ({ parameters; ascription; _ } as functor_ : Modules.functor_) =
  let of_parameter ({ syntax; module_type; seen } : Modules.parameter) =
    of_module_type file ~around:seen (Functor_param.module_type syntax)
    @ with_modules_inside file (Functor_param.name syntax) module_type
  in
  List.concat_map of_parameter parameters
  @ Option.fold ~none:[] ~some:(of_ascription file None) ascription
  @ List.concat_map (of_body file)
      (Modules.bodies_of_functor functor_ file.names)

let in_files files =
  let in_file (file : Driver.file) =
    let decls = File.decls file.tree in
    List.concat_map (of_body file) (Modules.bodies_of_file decls file.names)
    @ List.concat_map (of_functor file)
        (Modules.written_functors decls file.names)
  in
  List.concat_map in_file files

let rec declared_as instances symbol =
  let in_base { module_; origin; _ } =
    match origin with
    | From base -> Modules.counterpart (Modules.pair_with module_ base) symbol
    | In_braces -> None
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
  let is_made id made =
    Modules.instance_id made.module_
    |> Option.exists (Symbol.Instance_id.equal id)
  in
  let made =
    Modules.instance_id module_
    |> Option.and_then (fun id -> List.find_opt (is_made id) instances)
  in
  match made with
  | Some { file; name = Some name; _ } -> Some (file, name)
  | Some { name = None; origin = From base; _ } -> place_of instances base
  | Some { name = None; origin = In_braces; _ } | None -> None
