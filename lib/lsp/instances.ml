open Ast

type origin =
  | From of Modules.t
  | Second_name_of_argument of Modules.t
  | In_braces

type binding = { parameter : Modules.t; given : Modules.t }

type t = {
  file : Driver.file;
  name : Token.t option;
  module_ : Modules.t;
  origin : origin;
  code : Modules.t option;
  functors : Modules.paired_functor list;
  bindings : binding list;
}

type 'a step = {
  found : 'a;
  bindings : binding list;
  bindings_around : binding list;
}

let bindings_of =
  List.map (fun ({ parameter; given; at = _ } : Modules.argument) ->
      { parameter; given })

let bindings_around around =
  Modules.applications_around around
  |> List.concat_map (fun ({ arguments; _ } : Modules.application_around) ->
      bindings_of arguments)

(* The instance called [name], whose definitions are in [code], and each module in
   it, which has no name of its own here. So have the parameters and the results of
   the functors in them. *)
let rec of_pairs ?code ?(bindings = []) file name pairs =
  let of_functors pair =
    Modules.paired_functors pair
    |> List.concat_map (fun functors ->
        let parameters =
          Modules.pair_parameters functors
          |> List.map (fun ({ declared; other; _ } : Modules.paired) ->
              { parameter = declared; given = other })
        in
        Modules.pair_functor functors
        |> of_pairs ~bindings:(parameters @ bindings) file None)
  in
  pairs
  |> List.concat_map
       (fun
         ({ path; declared = base; other = module_ } as pair : Modules.paired)
       ->
         let is_outermost = List.is_empty path in
         {
           file;
           name = (if is_outermost then name else None);
           module_;
           origin = From base;
           code = (if is_outermost then code else None);
           functors = Modules.paired_functors pair;
           bindings;
         }
         :: of_functors pair)

(* `s` and `s::order` for `module s : S = a;`, where `S` declares `order`. *)
let with_modules_inside ?code file name
    ({ base; result; at = _ } : Modules.instantiated) =
  Modules.pair_instance base result |> of_pairs ?code file name

(* `u::pick` for `module u = use(coll);`, if the body of `use` has `module pick =
   c::sorted;`, and each functor in what that makes. *)
let rec of_shown_functor ~bindings file
    ({ of_parameter; in_result; inside; _ } : Modules.shown_functor) =
  {
    file;
    name = None;
    module_ = in_result.makes;
    origin = From of_parameter.makes;
    code = None;
    functors = [ { path = []; declared = of_parameter; other = in_result } ];
    bindings;
  }
  :: List.concat_map (of_shown_functor ~bindings file) inside

(* `a::copy` for `module a = apply(keys);`, if the body of `apply` has `module copy
   = elem;`. *)
let of_named_parameter ~bindings file ({ declared; other; _ } : Modules.paired)
    =
  {
    file;
    name = None;
    module_ = other;
    origin = Second_name_of_argument declared;
    code = None;
    functors = [];
    bindings;
  }

(* What a functor makes, and each module in that which has a module type. *)
let of_application (file : Driver.file) name node =
  match Modules.written_application node file.names with
  | None -> []
  | Some ({ shown; named_parameters; arguments; around; _ } as application) ->
      let bindings = bindings_of arguments @ bindings_around around in
      of_pairs ~bindings file name shown
      @ List.map (of_named_parameter ~bindings file) named_parameters
      @ List.concat_map
          (of_shown_functor ~bindings file)
          (Modules.shown_functors application)

(* What the module type of a body makes: an instance for the users, which can have
   a name, and the one that the body starts from. *)
let of_ascription ?code file name : Modules.ascription -> t list = function
  | Without_body { base; result; at } ->
      with_modules_inside file name { base; result; at }
  | With_body { base; inherited; result; at } ->
      with_modules_inside file None { base; result = inherited; at }
      @ Option.fold result ~none:[] ~some:(fun result ->
          with_modules_inside ?code file name { base; result; at })
  | Of_interface { declared; inherited; arguments = _; at }
  | Of_declaration { declared; inherited; at } ->
      with_modules_inside file None { base = declared; result = inherited; at }

(* `module name { ... }` or `module name : S { ... }`. *)
let of_module_with_body file name
    ({ ascription; body = { names; _ } } : Modules.module_with_body) =
  {
    file;
    name;
    module_ = names;
    origin = In_braces;
    code = None;
    functors = [];
    bindings = [];
  }
  :: Option.fold ascription ~none:[] ~some:(of_ascription ~code:names file name)

let rec of_decl (file : Driver.file) ~around = function
  | Decl_module decl ->
      let name = Module_decl.name decl in
      let with_type =
        match Modules.written_module_with_type decl file.names with
        | Some (Ascribed { base; result; at; implementation = code }) ->
            with_modules_inside ~code file name { base; result; at }
        | Some (Named_parameter { parameter = base; result; at }) ->
            with_modules_inside ~code:base file name { base; result; at }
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
    ({ parameters; ascription; body; _ } as functor_ : Modules.functor_) =
  let of_parameter ({ syntax; module_type; seen } : Modules.parameter) =
    of_module_type file ~around:seen (Functor_param.module_type syntax)
    @ with_modules_inside file (Functor_param.name syntax) module_type
  in
  let code = Option.map (fun ({ names; _ } : Modules.body) -> names) body in
  List.concat_map of_parameter parameters
  @ Option.fold ~none:[] ~some:(of_ascription ?code file None) ascription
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

(* What a functor makes with an argument of its own is the same in each instance of
   the functor around it, so [symbol] can be its own counterpart in one of them:

     module top(elem : Any) {
         module a = cell(below);        `a::Cell` in `top` and in `top(x)`
     } *)
let other_counterpart declared other symbol =
  match Modules.counterpart (Modules.pair_with declared other) symbol with
  | Some found when not (Symbol.equal found symbol) -> Some found
  | Some _ | None -> None

let in_base symbol { module_; origin; _ } =
  match origin with
  | From base -> other_counterpart module_ base symbol
  | Second_name_of_argument _ | In_braces -> None

let rec declared_as instances symbol =
  match List.find_map (in_base symbol) instances with
  | Some declared -> declared_as instances declared
  | None -> symbol

(* [pairs], with the parameters and the results of the functors in them. The step
   from a declared one to the other leads into another functor:

     m::make    make(elem : Any)       the search is at what this makes
     tools      make(e : Any)          and goes on here, where `e` is `elem` *)
let rec steps_inside ?(bindings = []) ?(around = []) pairs =
  let of_functors (functors : Modules.paired_functor) =
    let parameters =
      Modules.pair_parameters functors
      |> List.map (fun ({ declared; other; _ } : Modules.paired) ->
          { parameter = other; given = declared })
    in
    Modules.pair_functor functors
    |> steps_inside ~bindings:(parameters @ bindings)
         ~around:(bindings_around functors.other.around @ around)
  in
  pairs
  |> List.concat_map (fun pair ->
      { found = pair; bindings; bindings_around = around }
      :: List.concat_map of_functors (Modules.paired_functors pair))

(* The first of [steps] in which [counterpart] finds something. *)
let first_counterpart counterpart steps =
  List.find_map
    (fun ({ found = pair; _ } as step) ->
      counterpart pair |> Option.map (fun found -> { step with found }))
    steps

let symbol_counterpart symbol ({ declared; other; _ } : Modules.paired) =
  other_counterpart declared other symbol

let is_same_instance a b =
  Option.is_some (Modules.instance_id a)
  && Option.equal Symbol.Instance_id.equal (Modules.instance_id a)
       (Modules.instance_id b)

let module_counterpart module_ ({ declared; other; _ } : Modules.paired) =
  if is_same_instance declared module_ && not (is_same_instance other module_)
  then Some other
  else None

let functor_counterpart functor_ pair =
  Modules.paired_functors pair
  |> List.find_map (fun ({ declared; other; _ } : Modules.paired_functor) ->
      if
        Symbol.Application.equal_functors declared.functor_ functor_
        && not (Symbol.Application.equal_functors other.functor_ functor_)
      then Some other.functor_
      else None)

let first_in_code counterpart instances =
  instances
  |> List.find_map (fun { module_; code; _ } ->
      Option.and_then
        (fun code ->
          Modules.pair_with module_ code
          |> steps_inside
          |> first_counterpart counterpart)
        code)

let first_in_base step_to instances =
  instances
  |> List.find_map (fun ({ bindings; _ } as instance : t) ->
      step_to instance
      |> Option.map (fun found -> { found; bindings; bindings_around = [] }))

let made_from instances symbol =
  match first_in_code (symbol_counterpart symbol) instances with
  | Some _ as defined -> defined
  | None -> first_in_base (in_base symbol) instances

let module_made_from instances module_ =
  let in_base { name; module_ = made; origin; _ } =
    match (name, origin) with
    | None, (From base | Second_name_of_argument base)
      when is_same_instance made module_ ->
        Some base
    | (Some _ | None), (From _ | Second_name_of_argument _ | In_braces) -> None
  in
  match first_in_code (module_counterpart module_) instances with
  | Some _ as defined -> defined
  | None -> first_in_base in_base instances

let functor_copied_from instances functor_ =
  let in_base { functors; _ } =
    functors
    |> List.find_map (fun ({ declared; other; _ } : Modules.paired_functor) ->
        if
          Symbol.Application.equal_functors other.functor_ functor_
          && not (Symbol.Application.equal_functors declared.functor_ functor_)
        then Some declared.functor_
        else None)
  in
  first_in_base in_base instances

let functor_in_body instances (functor_ : Symbol.Application.functor_) =
  let is_made_by application (other : Symbol.Application.functor_) =
    match other.written_in with
    | Application made_by -> Symbol.Application.equal made_by application
    | File_top | Body_of _ -> false
  in
  let in_base application ({ functors; _ } : t) =
    functors
    |> List.find_map (fun ({ declared; other; _ } : Modules.paired_functor) ->
        if
          Symbol.Application.equal_functors other.functor_ functor_
          && Symbol.Application.equal_functors declared.functor_ functor_
          && is_made_by application other.functor_
          && not (is_made_by application declared.functor_)
        then Some declared.functor_
        else None)
  in
  match functor_.written_in with
  | Application application -> first_in_base (in_base application) instances
  | File_top | Body_of _ -> None

let rec functor_declared_as instances functor_ =
  match functor_copied_from instances functor_ with
  | Some { found; _ } -> functor_declared_as instances found
  | None -> functor_

let functor_in_code instances functor_ =
  first_in_code (functor_counterpart functor_) instances

let rec place_of instances module_ =
  match
    List.find_opt (fun made -> is_same_instance made.module_ module_) instances
  with
  | Some { file; name = Some name; _ } -> Some (file, name)
  | Some { name = None; origin = From base | Second_name_of_argument base; _ }
    ->
      place_of instances base
  | Some { name = None; origin = In_braces; _ } | None -> None

(* The modules that the interface of [file] declares by a module type, and what
   the functors in it make, each with the one that [file] defines it as, and those
   inside them. *)
let defined_for_interface (file : Driver.file) =
  let decls = File.decls file.tree in
  let of_module = function
    | Decl_module decl ->
        Modules.written_definition decl file.names
        |> Option.fold ~none:[]
             ~some:(fun
                 ({ declared; implementation; _ } : Modules.defined_module) ->
               Modules.pair_with declared implementation |> steps_inside)
    | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_using _ | Decl_static_assert _
    | Decl_macro _ | Decl_attr _ | Decl_module_type _ | Decl_error _ ->
        []
  in
  let of_functor ({ defines; _ } : Modules.functor_) =
    Option.fold defines ~none:[]
      ~some:(fun
          ({ arguments; declared; shown; _ } : Modules.functor_definition) ->
        Modules.pair_with declared shown
        |> steps_inside ~bindings:(bindings_of arguments))
  in
  List.concat_map of_module decls
  @ List.concat_map of_functor (Modules.written_functors decls file.names)

let definition_of file symbol =
  defined_for_interface file |> first_counterpart (symbol_counterpart symbol)

let module_definition_of file module_ =
  defined_for_interface file |> first_counterpart (module_counterpart module_)

let functor_definition_of file functor_ =
  defined_for_interface file |> first_counterpart (functor_counterpart functor_)

let steps_to_given { parameter; given } =
  Modules.pair_with parameter given |> steps_inside

let given_for binding symbol =
  steps_to_given binding |> first_counterpart (symbol_counterpart symbol)

let module_given_for binding module_ =
  steps_to_given binding |> first_counterpart (module_counterpart module_)

let functor_given_for binding functor_ =
  steps_to_given binding |> first_counterpart (functor_counterpart functor_)
