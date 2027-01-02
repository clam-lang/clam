open Ast

type origin = From of Modules.t | Second_name_of_argument of Modules.t
type naming = Named | Nameless

type binding = {
  parameter : Modules.t;
  given : Modules.t;
  loaded : Modules.Loaded.t;
}

type t = {
  naming : naming;
  module_ : Modules.t;
  origin : origin;
  code : Modules.t option;
  functors : Modules.paired_functor list;
  bindings : binding list;
  alias_target : Modules.t option;
}

type 'a step = {
  found : 'a;
  bindings : binding list;
  bindings_around : binding list;
}

let binding_of ~loaded ({ parameter; given; _ } : Modules.argument) =
  { parameter; given = Modules.Loaded.at given loaded; loaded }

let bindings_of ~loaded = List.map (binding_of ~loaded)

let bindings_around ~loaded around =
  Modules.applications_around around
  |> List.concat_map (fun ({ arguments; _ } : Modules.application_around) ->
      bindings_of ~loaded arguments)

(* For a pair of [pairs] whose declared module is another name, as `again` of

     module type Holds {
         module order : Any;
         module again = order;
     }
     module cell(e : Holds) { }

   the module of [pairs] that is paired with what it is another name for: `e::order`
   for `e::again`. The instance has a module of its own for each name, so only
   this pairing says that the two are one. *)
let alias_targets ~loaded pairs =
  (* [Modules.aliased] gives the module itself for one that is no other name.
     [Modules.t] is abstract here, so its [alias_of] can't be read. *)
  let is_alias module_ = not (Modules.aliased ~loaded module_ == module_) in
  let of_declared =
    List.fold_left
      (fun map ({ declared; other; _ } : Modules.paired) ->
        if is_alias declared then map
        else Modules.Module_map.add declared other map)
      Modules.Module_map.empty pairs
  in
  fun ({ declared; _ } : Modules.paired) ->
    (* This finds the target, `order` for `again`, only because
       [Modules.Module_map] compares modules by what [Modules.aliased] gives. *)
    if is_alias declared then Modules.Module_map.find_opt declared of_declared
    else None

(* The instance called [name], whose definitions are in [code], and each module in
   it, which has no name of its own here. So have the parameters and the results of
   the functors in them. *)
let rec of_pairs ~loaded ?code ?(bindings = []) naming pairs =
  let of_functors pair =
    Modules.paired_functors ~loaded pair
    |> List.concat_map (fun functors ->
        let parameters =
          Modules.pair_parameters ~loaded functors
          |> List.map (fun ({ declared; other; _ } : Modules.paired) ->
              { parameter = declared; given = other; loaded })
        in
        Modules.pair_functor ~loaded functors
        |> of_pairs ~loaded ~bindings:(parameters @ bindings) Nameless)
  in
  let alias_target = alias_targets ~loaded pairs in
  pairs
  |> List.concat_map
       (fun
         ({ path; declared = base; other = module_ } as pair : Modules.paired)
       ->
         let is_outermost = List.is_empty path in
         {
           naming = (if is_outermost then naming else Nameless);
           module_;
           origin = From base;
           code = (if is_outermost then code else None);
           functors = Modules.paired_functors ~loaded pair;
           bindings;
           alias_target = alias_target pair;
         }
         :: of_functors pair)

(* `s` and `s::order` for `module s : S = a;`, where `S` declares `order`. *)
let with_modules_inside ~loaded ?code naming
    ({ base; result; at = _ } : Modules.instantiated) =
  Modules.pair_instance ~loaded base result |> of_pairs ~loaded ?code naming

(* `u::pick` for `module u = use(coll);`, if the body of `use` has `module pick =
   c::sorted;`, and each functor in what that makes. *)
let rec of_shown_functor ~bindings
    ({ of_parameter; in_result; inside; _ } : Modules.shown_functor) =
  {
    naming = Nameless;
    module_ = in_result.makes;
    origin = From of_parameter.makes;
    code = None;
    functors = [ { path = []; declared = of_parameter; other = in_result } ];
    bindings;
    alias_target = None;
  }
  :: List.concat_map (of_shown_functor ~bindings) inside

(* `a::copy` for `module a = apply(keys);`, if the body of `apply` has `module copy
   = elem;`. *)
let of_named_parameter ~bindings ({ declared; other; _ } : Modules.paired) =
  {
    naming = Nameless;
    module_ = other;
    origin = Second_name_of_argument declared;
    code = None;
    functors = [];
    bindings;
    alias_target = None;
  }

(* What a functor makes, and each module in that which has a module type. *)
let of_application ~loaded (file : Driver.file) naming node =
  match Modules.written_application node file.names with
  | None -> []
  | Some ({ shown; named_parameters; arguments; around; _ } as application) ->
      let bindings =
        bindings_of ~loaded arguments @ bindings_around ~loaded around
      in
      of_pairs ~loaded ~bindings naming (Modules.pairs_at ~loaded shown)
      @ List.map
          (of_named_parameter ~bindings)
          (Modules.pairs_at ~loaded named_parameters)
      @ List.concat_map
          (of_shown_functor ~bindings)
          (Modules.shown_functors application)

(* What the module type of a body makes: an instance for the users, which can have
   a name, and the one that the body starts from. *)
let of_ascription ~loaded ?code naming : Modules.ascription -> t list = function
  | Without_body { base; result; at } ->
      with_modules_inside ~loaded naming { base; result; at }
  | With_body { base; inherited; result; at } ->
      with_modules_inside ~loaded ?code Nameless
        { base; result = inherited; at }
      @ Option.fold result ~none:[] ~some:(fun result ->
          with_modules_inside ~loaded ?code naming { base; result; at })
  | Of_interface { declared; inherited; arguments = _; at }
  | Of_declaration { declared; inherited; at } ->
      with_modules_inside ~loaded ?code Nameless
        { base = declared; result = inherited; at }

(* What the module type of `module name : S { ... }` makes. *)
let of_module_with_body ~loaded naming
    ({ ascription; body = { names; _ } } : Modules.module_with_body) =
  Option.fold ascription ~none:[]
    ~some:(of_ascription ~loaded ~code:names naming)

(* Whether the declaration has a name: an error without one names nothing. *)
let naming_of = function Some (_ : Token.t) -> Named | None -> Nameless

let rec of_decl ~loaded (file : Driver.file) ~around = function
  | Decl_module decl ->
      let naming = naming_of (Module_decl.name decl) in
      let with_type =
        match Modules.written_module_with_type ~loaded decl file.names with
        | Some (Ascribed { base; result; at; implementation = code }) ->
            with_modules_inside ~loaded ~code naming { base; result; at }
        | Some (Named_parameter { parameter = base; result; at }) ->
            with_modules_inside ~loaded ~code:base naming { base; result; at }
        | Some (Declared made) -> with_modules_inside ~loaded naming made
        | None -> []
      in
      let made =
        match Module_decl.form decl with
        | Some (Module_bound (Me_apply node)) ->
            of_application ~loaded file naming node
        | Some (Module_with_body _) ->
            Modules.written_module decl ~seen:around file.names
            |> Option.fold ~none:[] ~some:(of_module_with_body ~loaded naming)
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
      of_module_type ~loaded file ~around ascription @ made @ with_type
  | Decl_module_type decl ->
      of_module_type ~loaded file ~around (Module_type_decl.module_type decl)
  | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_static_assert _ | Decl_macro _
  | Decl_attr _ | Decl_using _ | Decl_error _ ->
      []

and of_module_type ~loaded (file : Driver.file) ~around = function
  | Some (Mt_with node) ->
      Modules.written_refinement node file.names
      |> Option.fold ~none:[] ~some:(with_modules_inside ~loaded Nameless)
  | Some (Mt_body body) ->
      List.concat_map (of_decl ~loaded file ~around) (Mt_body.decls body)
  | Some (Mt_path _ | Mt_error _) | None -> []

let of_body ~loaded file ({ names; decls; owner = _ } : Modules.body) =
  List.concat_map (of_decl ~loaded file ~around:names) decls

let of_functor ~loaded (file : Driver.file)
    ({ parameters; ascription; body; _ } as functor_ : Modules.functor_) =
  let of_parameter ({ syntax; module_type; seen } : Modules.parameter) =
    of_module_type ~loaded file ~around:seen (Functor_param.module_type syntax)
    @ with_modules_inside ~loaded
        (naming_of (Functor_param.name syntax))
        module_type
  in
  let code = Option.map (fun ({ names; _ } : Modules.body) -> names) body in
  List.concat_map of_parameter parameters
  @ Option.fold ~none:[] ~some:(of_ascription ~loaded ?code Nameless) ascription
  @ List.concat_map (of_body ~loaded file)
      (Modules.bodies_of_functor functor_ file.names)

let all_in_files ~loaded files =
  let in_file (file : Driver.file) =
    let decls = File.decls file.tree in
    List.concat_map (of_body ~loaded file)
      (Modules.bodies_of_file decls file.names)
    @ List.concat_map (of_functor ~loaded file)
        (Modules.written_functors decls file.names)
  in
  List.concat_map in_file files

(* What a functor makes with an argument of its own is the same in each instance of
   the functor around it, so [symbol] can be its own counterpart in one of them:

     module top(elem : Any) {
         module a = cell(below);        `a::Cell` in `top` and in `top(x)`
     } *)
let other_counterpart ~loaded declared other symbol =
  match
    Modules.counterpart (Modules.pair_with ~loaded declared other) symbol
  with
  | Some found when not (Symbol.equal found symbol) -> Some found
  | Some _ | None -> None

(* [pairs], with the parameters and the results of the functors in them. The step
   from a declared one to the other leads into another functor:

     m::make    make(elem : Any)       the search is at what this makes
     tools      make(e : Any)          and goes on here, where `e` is `elem` *)
let rec steps_inside ~loaded ?(bindings = []) ?(around = []) pairs =
  let of_functors (functors : Modules.paired_functor) =
    let parameters =
      Modules.pair_parameters ~loaded functors
      |> List.map (fun ({ declared; other; _ } : Modules.paired) ->
          { parameter = other; given = declared; loaded })
    in
    Modules.pair_functor ~loaded functors
    |> steps_inside ~loaded ~bindings:(parameters @ bindings)
         ~around:(bindings_around ~loaded functors.other.around @ around)
  in
  pairs
  |> List.concat_map (fun pair ->
      { found = pair; bindings; bindings_around = around }
      :: List.concat_map of_functors (Modules.paired_functors ~loaded pair))

(* The first of [steps] in which [counterpart] finds something. *)
let first_counterpart counterpart steps =
  List.find_map
    (fun ({ found = pair; _ } as step) ->
      counterpart pair |> Option.map (fun found -> { step with found }))
    steps

let symbol_counterpart ~loaded symbol ({ declared; other; _ } : Modules.paired)
    =
  other_counterpart ~loaded declared other symbol

let is_same_instance a b =
  Option.is_some (Modules.instance_id a)
  && Option.equal Symbol.Instance_id.equal (Modules.instance_id a)
       (Modules.instance_id b)

let module_counterpart module_ ({ declared; other; _ } : Modules.paired) =
  if is_same_instance declared module_ && not (is_same_instance other module_)
  then Some other
  else None

let functor_counterpart ~loaded functor_ pair =
  Modules.paired_functors ~loaded pair
  |> List.find_map (fun ({ declared; other; _ } : Modules.paired_functor) ->
      if
        Symbol.Application.equal_functors declared.functor_ functor_
        && not (Symbol.Application.equal_functors other.functor_ functor_)
      then Some other.functor_
      else None)

(* The modules that the interface of [file] declares by a module type, and what
   the functors in it make, each with the one that [file] defines it as, and those
   inside them. *)
let defined_for_interface ~loaded (file : Driver.file) =
  let decls = File.decls file.tree in
  let of_module = function
    | Decl_module decl ->
        Modules.written_definition ~loaded decl file.names
        |> Option.fold ~none:[]
             ~some:(fun
                 ({ declared; implementation; _ } : Modules.defined_module) ->
               Modules.pair_with ~loaded declared implementation
               |> steps_inside ~loaded)
    | Decl_fn _ | Decl_var _ | Decl_type _ | Decl_using _ | Decl_static_assert _
    | Decl_macro _ | Decl_attr _ | Decl_module_type _ | Decl_error _ ->
        []
  in
  let of_functor ({ defines; _ } : Modules.functor_) =
    Option.fold defines ~none:[]
      ~some:(fun
          ({ arguments; declared; shown; _ } : Modules.functor_definition) ->
        Modules.pair_with ~loaded declared shown
        |> steps_inside ~loaded ~bindings:(bindings_of ~loaded arguments))
  in
  List.concat_map of_module decls
  @ List.concat_map of_functor (Modules.written_functors decls file.names)

let steps_to_given { parameter; given; loaded } =
  Modules.pair_with ~loaded parameter given |> steps_inside ~loaded

let given_for binding symbol =
  steps_to_given binding
  |> first_counterpart (symbol_counterpart ~loaded:binding.loaded symbol)

let module_given_for binding module_ =
  steps_to_given binding |> first_counterpart (module_counterpart module_)

let functor_given_for binding functor_ =
  steps_to_given binding
  |> first_counterpart (functor_counterpart ~loaded:binding.loaded functor_)

(* {1 Indexes}

   A search asks for one step at a time, and a highlight asks for many. So what
   the steps can lead to is put in maps once, in the order in which a search would
   find it, and the first of each key is kept. *)

let first_of_symbol key value map =
  if Symbol.Map.mem key map then map else Symbol.Map.add key value map

let first_of_instance key value map =
  if Symbol.Instance_id.Map.mem key map then map
  else Symbol.Instance_id.Map.add key value map

let first_of_functor key value map =
  if Symbol.Application.Functor_map.mem key map then map
  else Symbol.Application.Functor_map.add key value map

(* What [Modules.counterpart pairs] gives, for each symbol that it gives
   something for. *)
let counterparts pairs =
  let of_pair found ({ declared; other; _ } : Modules.paired) =
    let add found ({ symbol; _ } : Modules.entity) =
      let name = Symbol.name symbol in
      match (Modules.find name declared, Modules.find name other) with
      | Some (Known own), Some (Known counterpart)
        when Symbol.equal own.symbol symbol ->
          first_of_symbol symbol counterpart.symbol found
      | (Some (Known _ | Unknown | Unusable _) | None), _ -> found
    in
    List.fold_left add found (Modules.entities declared)
  in
  List.fold_left of_pair Symbol.Map.empty pairs

type steps = {
  symbols : Symbol.t step Symbol.Map.t;
  modules : Modules.t step Symbol.Instance_id.Map.t;
  functors : Symbol.Application.functor_ step Symbol.Application.Functor_map.t;
}

(* Where [first_counterpart] finds each symbol, module and functor in [steps]. *)
let index_steps ~loaded steps =
  let add index
      ({ found = ({ declared; other; _ } : Modules.paired); _ } as step) =
    let symbols =
      Symbol.Map.fold
        (fun symbol found symbols ->
          if Symbol.equal found symbol then symbols
          else first_of_symbol symbol { step with found } symbols)
        (counterparts (Modules.pair_with ~loaded declared other))
        index.symbols
    in
    let modules =
      match Modules.instance_id declared with
      | Some id when not (is_same_instance other declared) ->
          first_of_instance id { step with found = other } index.modules
      | Some _ | None -> index.modules
    in
    let functors =
      List.fold_left
        (fun functors ({ declared; other; _ } : Modules.paired_functor) ->
          if Symbol.Application.equal_functors declared.functor_ other.functor_
          then functors
          else
            first_of_functor declared.functor_
              { step with found = other.functor_ }
              functors)
        index.functors
        (Modules.paired_functors ~loaded step.found)
    in
    { symbols; modules; functors }
  in
  List.fold_left add
    {
      symbols = Symbol.Map.empty;
      modules = Symbol.Instance_id.Map.empty;
      functors = Symbol.Application.Functor_map.empty;
    }
    steps

let in_base ~found ~bindings = { found; bindings; bindings_around = [] }

type index = {
  in_code : steps Lazy.t;
  symbols_in_base : Symbol.t step Symbol.Map.t Lazy.t;
  modules_in_base : Modules.t step Symbol.Instance_id.Map.t Lazy.t;
  named : t Symbol.Instance_id.Map.t Lazy.t;
  functors_copied :
    Symbol.Application.functor_ step Symbol.Application.Functor_map.t Lazy.t;
  functors_in_body :
    Symbol.Application.functor_ step Symbol.Application.Map.t
    Symbol.Application.Functor_map.t
    Lazy.t;
  module_types_in_base : Modules.t Modules.Module_type_map.t Lazy.t;
  in_alias_targets : steps Lazy.t;
}

let steps_in_code ~loaded instances =
  instances
  |> List.concat_map (fun { module_; code; _ } ->
      Option.fold code ~none:[] ~some:(fun code ->
          Modules.pair_with ~loaded module_ code |> steps_inside ~loaded))

let symbols_in_base ~loaded instances =
  List.fold_left
    (fun index { module_; origin; bindings; _ } ->
      match origin with
      | From base ->
          Symbol.Map.fold
            (fun symbol found index ->
              if Symbol.equal found symbol then index
              else first_of_symbol symbol (in_base ~found ~bindings) index)
            (counterparts (Modules.pair_with ~loaded module_ base))
            index
      | Second_name_of_argument _ -> index)
    Symbol.Map.empty instances

let modules_in_base instances =
  List.fold_left
    (fun index { naming; module_; origin; bindings; _ } ->
      match (naming, origin, Modules.instance_id module_) with
      | Nameless, (From base | Second_name_of_argument base), Some id ->
          first_of_instance id (in_base ~found:base ~bindings) index
      | (Named | Nameless), (From _ | Second_name_of_argument _), _ -> index)
    Symbol.Instance_id.Map.empty instances

let named instances =
  List.fold_left
    (fun index instance ->
      match Modules.instance_id instance.module_ with
      | Some id -> first_of_instance id instance index
      | None -> index)
    Symbol.Instance_id.Map.empty instances

let functors_copied instances =
  List.fold_left
    (fun index { functors; bindings; _ } ->
      List.fold_left
        (fun index ({ declared; other; _ } : Modules.paired_functor) ->
          if Symbol.Application.equal_functors declared.functor_ other.functor_
          then index
          else
            first_of_functor other.functor_
              (in_base ~found:declared.functor_ ~bindings)
              index)
        index functors)
    Symbol.Application.Functor_map.empty instances

(* The application that makes the module that [functor_] is in, if one does. *)
let made_by (functor_ : Symbol.Application.functor_) =
  match functor_.written_in with
  | Application application -> Some application
  | File_top | Body_of _ -> None

(* By the functor, and then by the application that makes the module that it is
   in, as [functor_in_body] asks. *)
let functors_in_body instances =
  let add bindings index ({ declared; other; _ } : Modules.paired_functor) =
    match made_by other.functor_ with
    | Some application
      when Symbol.Application.equal_functors declared.functor_ other.functor_
           && not
                (Option.exists
                   (Symbol.Application.equal application)
                   (made_by declared.functor_)) ->
        let of_functor =
          Symbol.Application.Functor_map.find_opt other.functor_ index
          |> Option.value ~default:Symbol.Application.Map.empty
        in
        if Symbol.Application.Map.mem application of_functor then index
        else
          Symbol.Application.Functor_map.add other.functor_
            (Symbol.Application.Map.add application
               (in_base ~found:declared.functor_ ~bindings)
               of_functor)
            index
    | Some _ | None -> index
  in
  List.fold_left
    (fun index { functors; bindings; _ } ->
      List.fold_left (add bindings) index functors)
    Symbol.Application.Functor_map.empty instances

(* By a module type of an instance, the one of the same name in what the
   instance is made from, if that is another. Two names for one module type, as
   `Alias` after `module type Alias = In;`, are one key, which keeps the first
   that it is found by. *)
let module_types_in_base instances =
  let add base index (name, made) =
    match Modules.find_module_type name base with
    | Some (Known of_base)
      when (not (Modules.equal_module_types of_base made))
           && not (Modules.Module_type_map.mem made index) ->
        Modules.Module_type_map.add made of_base index
    | Some (Known _ | Unknown | Unusable _) | None -> index
  in
  List.fold_left
    (fun index { module_; origin; _ } ->
      match origin with
      | From base ->
          List.fold_left (add base) index (Modules.known_module_types module_)
      | Second_name_of_argument _ -> index)
    Modules.Module_type_map.empty instances

let steps_in_alias_targets ~loaded instances =
  instances
  |> List.concat_map (fun { module_; alias_target; _ } ->
      Option.fold alias_target ~none:[] ~some:(fun target ->
          Modules.pair_with ~loaded module_ target |> steps_inside ~loaded))

let index_of ~loaded instances =
  {
    in_code = lazy (index_steps ~loaded (steps_in_code ~loaded instances));
    symbols_in_base = lazy (symbols_in_base ~loaded instances);
    modules_in_base = lazy (modules_in_base instances);
    named = lazy (named instances);
    functors_copied = lazy (functors_copied instances);
    functors_in_body = lazy (functors_in_body instances);
    module_types_in_base = lazy (module_types_in_base instances);
    in_alias_targets =
      lazy (index_steps ~loaded (steps_in_alias_targets ~loaded instances));
  }

let in_files ~loaded files = index_of ~loaded (all_in_files ~loaded files)

let rec declared_as index symbol =
  match Symbol.Map.find_opt symbol (Lazy.force index.symbols_in_base) with
  | Some { found; _ } -> declared_as index found
  | None -> symbol

let made_from index symbol =
  match Symbol.Map.find_opt symbol (Lazy.force index.in_code).symbols with
  | Some _ as defined -> defined
  | None -> Symbol.Map.find_opt symbol (Lazy.force index.symbols_in_base)

let module_made_from index module_ =
  Modules.instance_id module_
  |> Option.and_then (fun id ->
      match
        Symbol.Instance_id.Map.find_opt id (Lazy.force index.in_code).modules
      with
      | Some _ as defined -> defined
      | None ->
          Symbol.Instance_id.Map.find_opt id (Lazy.force index.modules_in_base))

let functor_copied_from index functor_ =
  Symbol.Application.Functor_map.find_opt functor_
    (Lazy.force index.functors_copied)

let functor_in_body index functor_ =
  made_by functor_
  |> Option.and_then (fun application ->
      Symbol.Application.Functor_map.find_opt functor_
        (Lazy.force index.functors_in_body)
      |> Option.and_then (Symbol.Application.Map.find_opt application))

let rec functor_declared_as index functor_ =
  match functor_copied_from index functor_ with
  | Some { found; _ } -> functor_declared_as index found
  | None -> functor_

let functor_in_code index functor_ =
  Symbol.Application.Functor_map.find_opt functor_
    (Lazy.force index.in_code).functors

let base_of_nameless index module_ =
  match
    Modules.instance_id module_
    |> Option.and_then (fun id ->
        Symbol.Instance_id.Map.find_opt id (Lazy.force index.named))
  with
  | Some
      {
        naming = Nameless;
        origin = From base | Second_name_of_argument base;
        _;
      } ->
      Some base
  | Some { naming = Named; _ } | None -> None

let module_type_in_base index declares =
  Modules.Module_type_map.find_opt declares
    (Lazy.force index.module_types_in_base)

let found_in_alias_target step = Option.map (fun { found; _ } -> found) step

let module_in_alias_target index module_ =
  Modules.instance_id module_
  |> Option.and_then (fun id ->
      Symbol.Instance_id.Map.find_opt id
        (Lazy.force index.in_alias_targets).modules)
  |> found_in_alias_target

let symbol_in_alias_target index symbol =
  Symbol.Map.find_opt symbol (Lazy.force index.in_alias_targets).symbols
  |> found_in_alias_target

let functor_in_alias_target index functor_ =
  Symbol.Application.Functor_map.find_opt functor_
    (Lazy.force index.in_alias_targets).functors
  |> found_in_alias_target

type beside = steps Lazy.t

(* Each functor that the interface of [file] declares and [file] defines as
   another, with a step to that one:

     // coll.clmi
     module again(elem : Any) : Any<Key = elem::Key>;
     // coll.clm
     module again = cell;               `again` goes to `cell`

   Only what the interface declares itself is here. One in a module that it
   declares by a module type is in [defined_for_interface], as its module is. *)
let functors_defined_as_others (file : Driver.file) =
  Modules.defined_by_others file.names
  |> List.filter_map
       (fun
         ({ functor_id; path; application; _ } : Modules.defined_by_another) ->
         match path with
         | [] ->
             Some
               ( functor_id,
                 {
                   found =
                     Symbol.Application.functor_applied
                       application.application_id;
                   bindings = [];
                   bindings_around = [];
                 } )
         | _ :: _ -> None)

let beside_interface ~loaded file =
  lazy
    (let steps = index_steps ~loaded (defined_for_interface ~loaded file) in
     {
       steps with
       functors =
         List.fold_left
           (fun functors (functor_, step) ->
             first_of_functor functor_ step functors)
           steps.functors
           (functors_defined_as_others file);
     })

let definition_of beside symbol =
  Symbol.Map.find_opt symbol (Lazy.force beside).symbols

let module_definition_of beside module_ =
  Modules.instance_id module_
  |> Option.and_then (fun id ->
      Symbol.Instance_id.Map.find_opt id (Lazy.force beside).modules)

let functor_definition_of beside functor_ =
  Symbol.Application.Functor_map.find_opt functor_ (Lazy.force beside).functors

(* {1 What is matched by name} *)

let pairs_of steps = List.map (fun { found; _ } -> found) steps

(* [module_] with what it is made from, with its code, and with the module that
   it is another name for in its instance. *)
let pairs_of_instance ~loaded { module_; origin; code; alias_target; _ } =
  let base =
    match origin with From base | Second_name_of_argument base -> base
  in
  let inside other =
    Option.fold other ~none:[] ~some:(fun other ->
        Modules.pair_with ~loaded module_ other
        |> steps_inside ~loaded |> pairs_of)
  in
  ({ path = []; declared = base; other = module_ } : Modules.paired)
  :: (inside code @ inside alias_target)

let pairs_of_arguments ~loaded arguments =
  List.concat_map
    (fun argument -> binding_of ~loaded argument |> steps_to_given |> pairs_of)
    arguments

(* What the interface says that a functor makes, with what the one makes that
   the file defines it as, and the parameters of the first with the arguments
   that it gives the second. *)
let pairs_of_defined_by_another ~loaded
    ({ definition = { declared; shown; _ }; application; _ } :
      Modules.defined_by_another) =
  (Modules.pair_with ~loaded declared shown |> steps_inside ~loaded |> pairs_of)
  @ pairs_of_arguments ~loaded application.arguments

let matched_by_name ~loaded (file : Driver.file) =
  let pairs =
    List.concat_map (pairs_of_instance ~loaded) (all_in_files ~loaded [ file ])
    @ List.concat_map
        (fun ({ arguments; _ } : Modules.application) ->
          pairs_of_arguments ~loaded arguments)
        (Modules.applications file.names)
    @ List.concat_map
        (pairs_of_defined_by_another ~loaded)
        (Modules.defined_by_others file.names)
    @ pairs_of (defined_for_interface ~loaded file)
  in
  pairs @ List.concat (Modules.pair_module_types ~loaded pairs)
