open Module_contents
module Instance_id = Symbol.Instance_id
module Module_id = Symbol.Module_id

type made = { instance : t; next_index : int }

type applied = {
  result : t;
  applied_again : application list;
  shown_functors : shown_functor list;
  next_index : int;
}

let nothing_becomes () =
  {
    instances = Instance_id.Map.empty;
    functors = Functor_map.empty;
    given_arguments = Instance_id.Map.empty;
    names = Symbol.Map.empty;
    made_inside = Symbol.Application.nothing_made_inside ();
  }

(* The application that a module is made for. *)
type applying = {
  application : Symbol.Application.t;
  made : Instance_id.t;
  module_ : Instance_id.t;
  made_in : Symbol.Application.functor_ option;
  arguments : argument list;
  around : around option;
}

(* A functor that the body of another one names, by its declaration and the module
   that it is in: `a` for `a::inner`. *)
module Functors_in_modules = Map.Make (struct
  type t = Symbol.Application.functor_ * Instance_id.t option

  let compare (a, in_a) (b, in_b) =
    match Symbol.Application.compare_functors a b with
    | 0 -> Option.compare Instance_id.compare in_a in_b
    | order -> order
end)

(* An alias sees only what is above it. So what is in a module type is made in the
   order in which it is written, and each alias finds its own in [becomes] or in
   [module_types]. *)
type progress = {
  loaded : Loaded.t;
  next_index : int;
  becomes : becomes;
  module_types : t Module_types.t;
  applying : applying option;
  applied_again : application list;  (** the last one first *)
  shown_functors : shown_functor Functors_in_modules.t;
      (** by the functor of the parameter *)
}

let nothing_made ~loaded ~next_index =
  {
    loaded;
    next_index;
    becomes = nothing_becomes ();
    module_types = Module_types.empty;
    applying = None;
    applied_again = [];
    shown_functors = Functors_in_modules.empty;
  }

(* Which symbols the names of an instance have. In what an application makes, a
   name of a parameter is the one that it [becomes] in the argument. *)
type symbols =
  | New
  | Kept
  | Kept_by_alias of { start : t place option }
      (** which is another name for the same module, by a path that starts at
          [start] *)
  | Kept_for_types  (** and for constants *)
  | Applied of { application : Symbol.Application.t; at : Source.Span.t }

(* What `module again = order;` in a module type is in an instance of it. *)
type aliases =
  | Same_module  (** `s::again` is `s::order`, for `module s : Holds = h;` *)
  | Another_name
      (** the same, but known to be a second name, as the instance is a module
          type: `module type Ints = Holds<Id = int>;` *)
  | Own_module
      (** `e::again` has the types of `e::order` and functions of its own, in a
          parameter `e : Holds` *)

let aliases_with_owner : Symbol.Owner.t -> aliases = function
  | Module_type -> Another_name
  | Parameter _ -> Own_module
  | In_file _ | Module _ | Functor _ | Application _ -> Same_module

(* What [functor_] has become. The `a::inner` and `b::inner` of two applications are
   one declaration, and are not in there: what they become is worked out from
   the application around them. *)
let functor_became becomes ({ functor_; around; _ } : applicable) =
  match around with
  | None -> Functor_map.find_opt functor_ becomes.functors
  | Some _ -> None

(* A file and C headers have no instance, and never become anything else. *)
let instance_at = function
  | Here m -> instance_id m
  | File _ | Headers _ -> None

let became becomes module_ =
  instance_at module_
  |> Option.and_then (fun instance ->
      Instance_id.Map.find_opt instance becomes.instances)

let follow_alias becomes = function
  | Known (Here (Plain module_)) as entry -> (
      match became becomes (Here module_) with
      | Some (Here made) -> Known (Here (Plain made))
      | Some (File module_id) -> Known (File module_id)
      | Some (Headers import) -> Known (Headers import)
      | None -> entry)
  | Known (Here (Functor functor_)) as entry ->
      functor_became becomes functor_
      |> Option.fold ~none:entry ~some:(fun made -> Known (Here (Functor made)))
  | (Known (File _ | Headers _) | Unknown | Unusable _) as entry -> entry

(* [becomes] with one more parameter in it, or what is given for one. *)
let with_parameter becomes =
  { becomes with made_inside = Symbol.Application.nothing_made_inside () }

let is_parameter m =
  match m.bodies with
  | Instance { owner = Parameter _; _ } | Module_body { owner = Parameter _; _ }
    ->
      true
  | Instance _ | Module_body _ | Of_file | Written_in _ -> false

(* The first counts. Of `use(coll)`, where the body of `use(c : Collections)` has
   `module again = c;`, the first is that `c::sorted` is `coll::sorted`. The
   `again::sorted` of the result is another functor, which shows less. *)
let add_functor ~(from : applicable) ~into becomes =
  let first = function Some _ as first -> first | None -> Some into in
  match from.around with
  | None ->
      let functors = Functor_map.update from.functor_ first becomes.functors in
      if Symbol.Application.is_of_parameter from.functor_ then
        with_parameter { becomes with functors }
      else { becomes with functors }
  | Some _ -> becomes

let add_names ~from ~into names =
  let add name entry names =
    match (entry, Names.find_opt name into.entities) with
    | Known { symbol; _ }, Some became -> Symbol.Map.add symbol became names
    | Known _, None | (Unknown | Unusable _), _ -> names
  in
  Names.fold add from.entities names

let add_becomes ~loaded ({ declared = from; other = into; _ } as pair : paired)
    becomes =
  let becomes =
    instance_id from
    |> Option.fold ~none:becomes ~some:(fun instance ->
        let becomes =
          {
            becomes with
            instances =
              Instance_id.Map.add instance (place ~loaded into)
                becomes.instances;
            names = add_names ~from ~into becomes.names;
          }
        in
        if is_parameter from then with_parameter becomes else becomes)
  in
  paired_functors ~loaded pair
  |> List.fold ~init:becomes
       (fun becomes ({ declared; other; _ } : paired_functor) ->
         add_functor ~from:declared ~into:other becomes)

(* Whether a module type can use what is in [whole], the one that is
   instantiated, as it was made there at any depth. What was there before
   [whole] has lower indices.

     module type Outer {
         type T;
         module type In { T* get(); }        made in `Outer`
         module type Other = Ord;            not, it is from outside
         module type Wrap {
             module type Alias = In;         made in `Outer`, but not in `Wrap`
         }
     } *)
let is_made_in whole (made : t) =
  Module_id.equal made.id whole.id && made.next_index > whole.first_index

(* Whether what is made of [whole] has another module type for [module_type]: one
   that is made in [whole], or one that an argument or what is around has already
   replaced. *)
let is_replaced (made : progress) whole (module_type : t) =
  is_made_in whole module_type
  || Module_types.mem module_type.bodies made.module_types

type nested =
  | Declared_module
  | Declared_functor of applicable
  | Alias of alias  (** `module again = order;` in a module type *)
  | Module_of_functor of { name : string }
      (** [module name : S = b;] or [module name { ... }] in the body of a
          functor *)
  | Nested_module_type

(* A module that is written in the body of a functor, or has a module type there, is
   another one in each application. An alias of it has another name than this. *)
let name_in_functor made =
  match made.bodies with
  | Instance { owner = Functor { path; _ }; _ }
  | Module_body { owner = Functor { path; _ }; _ } -> (
      match List.rev path with [] -> None | name :: _ -> Some name)
  | Instance _ | Module_body _ | Of_file | Written_in _ -> None

(* The modules and the module types in [base] that are made again, in the order in
   which they are written: each starts with the first index that was free there.
   One that declares nothing takes no index, and comes before what has the same
   one. Several names for a module with a module type give it several times. *)
let nested_in_order (made : progress) whole (base : t) =
  let module_ name =
    match Names.find_opt name base.modules with
    | Some (Known (Here (Plain ({ bodies = Instance _; _ } as nested)))) ->
        Some (name, Declared_module, nested)
    | Some
        (Known
           ( File _ | Headers _
           | Here (Plain { bodies = Of_file | Written_in _ | Module_body _; _ })
             )) ->
        failwith "a declared module that is not an instance"
    | Some (Known (Here (Functor functor_))) ->
        Some (name, Declared_functor functor_, functor_.makes)
    | Some (Unknown | Unusable _) | None -> None
  in
  let bound (name, entry) =
    match entry with
    | Known (Here (Plain ({ alias_of = Some alias; _ } as nested))) ->
        Some (name, Alias alias, nested)
    | Known (Here (Plain nested))
      when is_made_in whole nested
           && not (String.Set.mem name base.undefined_modules) ->
        name_in_functor nested
        |> Option.map (fun own_name ->
            (name, Module_of_functor { name = own_name }, nested))
    | Known (Here (Plain _ | Functor _) | File _ | Headers _)
    | Unknown | Unusable _ ->
        None
  in
  let module_type (name, entry) =
    match entry with
    | Known nested when is_replaced made whole nested ->
        Some (name, Nested_module_type, nested)
    | Known _ | Unknown | Unusable _ -> None
  in
  let place (_, _, { first_index; bodies; _ }) =
    match bodies with
    | Written_in { span; _ } -> (first_index, Some span.start)
    | Of_file | Module_body _ | Instance _ -> (first_index, None)
  in
  (* What is not written in braces comes after what is. *)
  let compare_starts start other_start =
    match (start, other_start) with
    | Some start, Some other_start -> Source.Offset.compare start other_start
    | Some _, None -> -1
    | None, Some _ -> 1
    | None, None -> 0
  in
  let compare a b =
    let index, start = place a and other_index, other_start = place b in
    match Int.compare index other_index with
    | 0 -> compare_starts start other_start
    | order -> order
  in
  List.filter_map module_ (String.Set.elements base.undefined_modules)
  @ List.filter_map bound (Names.bindings base.modules)
  @ List.filter_map module_type (Names.bindings base.module_types)
  |> List.sort compare

let is_made_again { becomes; _ } nested =
  Option.is_some (became becomes (Here nested))

(* What an alias stands for in the instance of a module type. With

     module type In {
         module shape = lib::shape;       Outside, `lib::shape`
         module again = shape;            By_name_there, `lib::shape`
     }

   an `e::In` can have an alias of a module in `e`. That is outside too. *)
type followed = By_name_there of t place | Outside of t place

let rec follow becomes ({ module_; start } : alias) =
  let starts_there = Option.and_then (became becomes) start in
  let followed =
    match (became becomes module_, module_) with
    | Some made, _ -> By_name_there made
    | None, Here { alias_of = Some alias; _ } -> follow becomes alias
    | None, (Here { alias_of = None; _ } | File _ | Headers _) ->
        Outside module_
  in
  match (followed, starts_there) with
  | Outside module_, Some _ -> By_name_there module_
  | (By_name_there _ | Outside _), _ -> followed

(* Whether a copy of [module_] has the modules inside it, and not copies of
   those. It is so for a file, and for all that is no part of a module type. *)
let shares_modules module_ =
  match module_.bodies with
  | Of_file | Module_body _
  | Instance { owner = In_file _ | Module _ | Functor _ | Application _; _ } ->
      true
  | Instance { owner = Parameter _ | Module_type; _ } | Written_in _ -> false

(* Says that [from] is [into], with each module and module type in it, so that
   what is made next finds them. *)
let rec add_made ~from ~into made =
  let module_type name entry module_types =
    match (entry, find_module_type name into) with
    | Known from, Some (Known into) ->
        Module_types.add from.bodies into module_types
    | (Known _ | Unknown | Unusable _), _ -> module_types
  in
  let module_ name entry made =
    match entry with
    | Known (Here (Plain ({ bodies = Instance _; _ } as nested)))
      when Option.is_some nested.alias_of
           || String.Set.mem name from.undefined_modules -> (
        match find_module ~loaded:made.loaded name into with
        | Some (Known (Plain into)) -> add_made ~from:nested ~into made
        | Some (Known (Functor _) | Unknown | Unusable _) | None -> made)
    | Known _ | Unknown | Unusable _ -> made
  in
  {
    made with
    becomes =
      add_becomes ~loaded:made.loaded
        { path = []; declared = from; other = into }
        made.becomes;
    module_types = Names.fold module_type from.module_types made.module_types;
  }
  |> Names.fold module_ from.modules

(* The functor at [path] in [m]. *)
let rec functor_at ~loaded path m =
  match path with
  | [] -> None
  | name :: rest -> (
      match (find_module ~loaded name m, rest) with
      | Some (Known (Functor functor_)), [] -> Some functor_
      | Some (Known (Plain inner)), _ :: _ -> functor_at ~loaded rest inner
      | Some (Known (Functor _)), _ :: _
      | Some (Known (Plain _)), []
      | (Some (Unknown | Unusable _) | None), _ ->
          None)

(* The functor that is given for [functor_], one of a parameter. [in_] is the
   module that it is in, if an application of another functor made that:

     module use(m : Makes, k : Ord) {
         module a = m::outer(k);
         module b = a::inner(k);
     }
     module u = use(coll, int_ord);

   For `m::outer` it is `coll::outer`. For the `inner` in `a` it is the one in
   what `a` has become, `coll::outer(int_ord)`. *)
let functor_given { loaded; becomes; _ } functor_ ~in_ =
  match (Symbol.Application.is_of_parameter functor_, in_) with
  | false, _ -> None
  | true, None -> Functor_map.find_opt functor_ becomes.functors
  | true, Some module_ ->
      Instance_id.Map.find_opt module_ becomes.instances
      |> Option.and_then (fun m ->
          functor_at ~loaded
            (Symbol.Application.path_in_body functor_)
            (with_hidden (Loaded.at m loaded)))
      |> Option.and_then (fun (given : applicable) ->
          if Symbol.Application.equal_functors given.functor_ functor_ then None
          else Some given)

(* The functor that is given for the one of a parameter which makes [m]. *)
let functor_given_for made m =
  made_by_application m
  |> Option.and_then (fun ({ functor_; _ } : Symbol.Application.t) ->
      let in_ =
        Option.and_then (fun { functor_in; _ } -> functor_in) m.applied_as
      in
      functor_given made functor_ ~in_)

let module_of_functor ({ around; _ } : applicable) =
  Option.map (fun ({ module_; _ } : around) -> module_) around

let is_shown_in_part made m =
  Option.is_some m.whole || Option.is_some (functor_given_for made m)

(* What is left of [m] with the names of [shown] only, which is [m] itself if that
   hides nothing. [module_], [functor_] and [module_type] do the same for what has
   one name in both, and give the next [state]. *)
let only_shown ~loaded state ~module_ ~functor_ ~module_type shown m =
  let only names all = Names.filter (fun name _ -> Names.mem name names) all in
  let has_more all names =
    Names.exists (fun name _ -> not (Names.mem name names)) all
  in
  let show_module name entry (modules, state, is_same) =
    let as_it_is kept = (Names.add name kept modules, state, is_same) in
    match (entry, Names.find_opt name m.modules) with
    | _, None -> (modules, state, is_same)
    | Known (File shown), Some (Known (File inner) as kept)
      when Module_id.equal shown inner ->
        as_it_is kept
    | _, Some kept -> (
        match (entry_at ~loaded entry, entry_at ~loaded kept) with
        | Known (Plain shown), Known (Plain inner) ->
            let result, state = module_ state name shown inner in
            let kept = place_entry ~loaded (Known (Plain result)) in
            (Names.add name kept modules, state, is_same && result == inner)
        | Known (Functor shown), Known (Functor found) ->
            let result, state = functor_ state shown ~found in
            ( Names.add name (Known (Here (Functor result))) modules,
              state,
              false )
        | (Known _ | Unknown | Unusable _), _ -> as_it_is kept)
  in
  let show_module_type name entry (module_types, state, is_same) =
    match (entry, Names.find_opt name m.module_types) with
    | _, None -> (module_types, state, is_same)
    | Known shown, Some (Known found) ->
        let result, state = module_type state shown found in
        ( Names.add name (Known result) module_types,
          state,
          is_same && result == found )
    | (Known _ | Unknown | Unusable _), Some entry ->
        (Names.add name entry module_types, state, is_same)
  in
  let modules, state, is_same =
    Names.fold show_module shown.modules (Names.empty, state, true)
  in
  let module_types, state, is_same =
    Names.fold show_module_type shown.module_types (Names.empty, state, is_same)
  in
  if
    is_same
    && not
         (has_more m.entities shown.entities
         || has_more m.modules shown.modules
         || has_more m.module_types shown.module_types)
  then (m, state)
  else
    ( {
        m with
        entities = only shown.entities m.entities;
        modules;
        module_types;
        undefined_modules =
          String.Set.filter
            (fun name -> Names.mem name shown.modules)
            m.undefined_modules;
      },
      state )

(* Two modules of which the first says what is shown of the second. *)
module Shown_pairs = Map.Make (struct
  type t = Module_key.t * Module_key.t

  let compare (a, b) (c, d) =
    match Module_key.compare a c with
    | 0 -> Module_key.compare b d
    | order -> order
end)

(* The module type [m] with no more of each module that it names than [shown] has.
   A module type has all the names of the one in [shown], but can have an alias of
   a module that hides something:

     module inner { int f() { return 1; }  int hidden() { return 2; } }
     module type Same { module x = inner; }

   If [shown] only has the `f` of `inner`, a `Same` only has `x::f`.

   An alias has the names of the module that it stands for, and an instance of a
   module type copies that module, so both are gone through if that hides
   something. Many aliases can lead to one module, so [done_] has what each pair
   gave. *)
let rec module_type_only_shown ~loaded done_ shown m =
  let pair = (Module_key.of_module shown, Module_key.of_module m) in
  match Shown_pairs.find_opt pair done_ with
  | Some result -> (result, done_)
  | None when same_declaration shown m -> (shown, done_)
  | None ->
      let result, done_ =
        match (shown.alias_of, m.alias_of) with
        | Some { module_ = target; _ }, Some ({ module_; _ } as alias) ->
            let module_ = Loaded.at module_ loaded in
            let target, done_ =
              module_type_only_shown ~loaded done_ (Loaded.at target loaded)
                module_
            in
            if target == module_ then (m, done_)
            else
              let result, done_ = names_only_shown ~loaded done_ shown m in
              let alias = { alias with module_ = place ~loaded target } in
              ({ result with alias_of = Some alias }, done_)
        | None, _ | _, None -> names_only_shown ~loaded done_ shown m
      in
      (result, Shown_pairs.add pair result done_)

and names_only_shown ~loaded done_ shown m =
  only_shown ~loaded done_
    ~module_:(fun done_ _ shown inner ->
      module_type_only_shown ~loaded done_ shown inner)
    ~functor_:(functor_only_shown ~loaded)
    ~module_type:(module_type_only_shown ~loaded)
    shown m

(* A functor that a module type declares stays the one that it is. *)
and functor_only_shown ~loaded done_ (shown : applicable) ~(found : applicable)
    =
  let taken index done_ found =
    match (Iarray.get shown.takes index, found) with
    | Module_of shown, Module_of found ->
        let base, done_ =
          module_type_only_shown ~loaded done_ shown.base found.base
        in
        let result, done_ =
          module_type_only_shown ~loaded done_ shown.result found.result
        in
        (done_, Module_of { base; result })
    | (Module_of _ | Reported), _ -> (done_, found)
  in
  let done_, takes =
    Iarray.to_list found.takes
    |> List.mapi (fun index found -> (index, found))
    |> List.fold_left_map
         (fun done_ (index, found) -> taken index done_ found)
         done_
  in
  let makes, done_ =
    module_type_only_shown ~loaded done_ shown.makes found.makes
  in
  ({ found with takes = Iarray.of_list takes; makes }, done_)

(* [m] with the names of [shown] only. A module in it that hides nothing stays the
   one that it is. [functor_] says what a functor of [shown] is, where [found] is
   the one of that name in [m]. *)
let showing_only ({ loaded; _ } as made : progress) ~functor_ ~owner shown m =
  let rec from ~owner state shown m =
    only_shown ~loaded state
      ~module_:(fun state name shown inner ->
        from ~owner:(Symbol.Owner.inside owner name) state shown inner)
      ~functor_:(fun (made, done_) shown ~found ->
        let result, made = functor_ made ~owner shown ~found in
        (result, (made, done_)))
      ~module_type:(fun (made, done_) shown found ->
        let result, done_ = module_type_only_shown ~loaded done_ shown found in
        (result, (made, done_)))
      shown m
  in
  let result, (made, _) = from ~owner (made, Shown_pairs.empty) shown m in
  (result, made)

let shown_in_part made ~functor_ ~owner ~shown m =
  let result, made = showing_only made ~functor_ ~owner shown m in
  ({ result with whole = Some m }, made)

(* The modules and the module types of an instance, while they are made. *)
type inside = {
  modules : module_ place entry Names.t;
  types : t entry Names.t;
  own_aliases : String.Set.t;
      (** the aliases that are modules of their own in a parameter *)
  made : progress;
}

(* The modules and functors that an instance of [base] still only declares. In a
   parameter with

     module order : Collections;
     module again = order;

   `again` is a module of its own, but its functors are those of `order`. *)
let declared_in base ~symbols =
  match symbols with
  | New | Kept | Kept_by_alias _ | Applied _ -> base.undefined_modules
  | Kept_for_types ->
      String.Set.filter
        (fun name ->
          match Names.find_opt name base.modules with
          | Some (Known (Here (Functor _))) -> false
          | Some
              ( Known (Here (Plain _) | File _ | Headers _)
              | Unknown | Unusable _ )
          | None ->
              true)
        base.undefined_modules

(* What an application in the body of a functor is, once that is applied:

     module map(elem : Ord) {
         module keys = sorted(elem);
         module down = reversed(elem);
         module falling = sorted(down);
     }
     module a = map(int_ord);              sorted(int_ord)
                                           sorted(reversed(int_ord)) *)
let argument_of_parameter becomes (argument : Symbol.Application.argument) =
  match argument.identity with
  | Parameter instance -> (
      match Instance_id.Map.find_opt instance becomes.given_arguments with
      | Some argument -> argument
      | None ->
          Instance_id.Map.find_opt instance becomes.instances
          |> Option.fold ~none:argument ~some:Argument.of_place)
  | File _ | C_headers _ | Made_by _ | Module _ -> argument

let functor_of_parameter becomes functor_ =
  if Symbol.Application.is_of_parameter functor_ then
    Functor_map.find_opt functor_ becomes.functors
    |> Option.map (fun ({ functor_; _ } : applicable) -> functor_)
  else None

let application_inside becomes ~outer =
  Symbol.Application.inside ~made_inside:becomes.made_inside ~outer
    ~functor_:(functor_of_parameter becomes)
    ~argument:(argument_of_parameter becomes)

let identity_inside becomes ~outer =
  Symbol.Application.argument_inside ~made_inside:becomes.made_inside ~outer
    ~functor_:(functor_of_parameter becomes)
    ~argument:(argument_of_parameter becomes)

(* [module_] says what a module of the body is now. *)
let arguments_inside becomes ~outer ~module_ =
  List.map (fun ({ given; identities; _ } as argument : argument) ->
      {
        argument with
        given = module_ given;
        identities = Paths.map (identity_inside becomes ~outer) identities;
      })

(* What makes the module that [base] is in the body of a functor, once that is
   applied, by [application]. For the `keys` above it is `sorted(int_ord)`, and
   not `map(int_ord)`. *)
let applied_with becomes ~application base =
  match base.bodies with
  | Instance { applied = Some { application = inner; of_ }; _ } ->
      { application = application_inside becomes ~outer:application inner; of_ }
  | Instance { applied = None; _ } | Of_file | Written_in _ | Module_body _ ->
      { application; of_ = base.bodies }

(* What the module [instance] of a body is in the instance. *)
let instance_inside becomes instance =
  Instance_id.Map.find_opt instance becomes.instances
  |> Option.and_then instance_at
  |> Option.value ~default:instance

(* How a module that the body makes is made in the instance. *)
let applied_as_inside { becomes; applying; _ } { arguments; functor_in; made } =
  let module_ m = became becomes m |> Option.value ~default:m in
  {
    arguments =
      (match applying with
      | Some { application; _ } ->
          arguments_inside becomes ~outer:application ~module_ arguments
      | None ->
          List.map
            (fun ({ given; _ } as argument : argument) ->
              { argument with given = module_ given })
            arguments);
    functor_in = Option.map (instance_inside becomes) functor_in;
    made =
      Option.fold applying ~none:made
        ~some:(fun ({ made = outer; _ } : applying) ->
          Instance_id.in_application ~made:outer made);
  }

let equal_functors = Symbol.Application.equal_functors

(* The application of [functor_], as something around what is applied. *)
let rec around_of functor_ : around option -> around option = function
  | Some ({ application; outer; _ } as around) ->
      if equal_functors functor_ application.functor_ then Some around
      else around_of functor_ outer
  | None -> None

(* What is around the functors that the body of an applied one has in it. *)
let around_inside { becomes; module_types; applying; _ } =
  applying
  |> Option.map
       (fun
         { application; made; module_; made_in; arguments; around } : around ->
         {
           application;
           made;
           module_;
           made_in;
           arguments;
           becomes;
           module_types;
           outer = around;
         })

(* What the application that made the module `k` of a body is, once that body is
   applied:

     module map(elem : Ord) {
         module k = outer(elem);         outer(elem) made k
         module mine = k::inner;
     }
     module a = map(int_ord);            outer(int_ord) made a::k *)
let rec moved_inside made ~(outer : around) ({ made_in; _ } as moved : around) =
  match Option.and_then (fun by -> around_of by (Some outer)) made_in with
  | None -> moved
  | Some of_body ->
      let module_ m = became made.becomes m |> Option.value ~default:m in
      let module_type (m : t) =
        Module_types.find_opt m.bodies made.module_types
        |> Option.value ~default:m
      in
      let name_inside entry =
        match entry with
        | Known { symbol; _ } ->
            Symbol.Map.find_opt symbol made.becomes.names
            |> Option.value ~default:entry
        | Unknown | Unusable _ -> entry
      in
      let of_the_application _ _of_body moved = Some moved in
      {
        application =
          application_inside made.becomes ~outer:outer.application
            moved.application;
        made = Instance_id.in_application ~made:of_body.made moved.made;
        module_ = instance_inside made.becomes moved.module_;
        made_in = of_body.made_in;
        arguments =
          arguments_inside made.becomes ~outer:outer.application ~module_
            moved.arguments;
        becomes =
          {
            instances =
              Instance_id.Map.map module_ moved.becomes.instances
              |> Instance_id.Map.union of_the_application made.becomes.instances;
            functors =
              Functor_map.map
                (functor_inside made ~outer)
                moved.becomes.functors
              |> Functor_map.union of_the_application made.becomes.functors;
            given_arguments =
              Instance_id.Map.map
                (identity_inside made.becomes ~outer:outer.application)
                moved.becomes.given_arguments
              |> Instance_id.Map.union of_the_application
                   made.becomes.given_arguments;
            names =
              Symbol.Map.map name_inside moved.becomes.names
              |> Symbol.Map.union of_the_application made.becomes.names;
            made_inside = Symbol.Application.nothing_made_inside ();
          };
        module_types =
          Module_types.map module_type moved.module_types
          |> Module_types.union of_the_application made.module_types;
        outer =
          around_functor_inside made ~outer moved.application.functor_
            moved.outer;
      }

(* What is around [functor_] in the module that is made, where [around] is what
   there is in the body. That is nothing if this body, or one around it, declares
   [functor_] itself. *)
and around_functor_inside made ~(outer : around)
    ({ written_in; _ } : Symbol.Application.functor_) around =
  match (around, written_in) with
  | Some around, _ -> Some (moved_inside made ~outer around)
  | None, Body_of functor_ -> around_of functor_ (Some outer)
  | None, (File_top | Application _) -> None

(* What a functor that the body of an applied one names is in the module that is
   made. For one that has become another, it is that. `inner` is `a::inner`
   there, if that body or one around it declares it. *)
and functor_inside made ~(outer : around)
    ({ functor_; around; _ } as applicable) =
  match functor_became made.becomes applicable with
  | Some became -> became
  | None ->
      let around = around_functor_inside made ~outer functor_ around in
      let functor_ =
        Symbol.Application.functor_inside functor_
          ~made_inside:made.becomes.made_inside ~outer:outer.application
          ~functor_:(functor_of_parameter made.becomes)
          ~argument:(argument_of_parameter made.becomes)
      in
      { applicable with functor_; around }

let bound_functor_inside made applicable =
  match around_inside made with
  | Some outer -> functor_inside made ~outer applicable
  | None ->
      functor_became made.becomes applicable |> Option.value ~default:applicable

let bound_inside made =
  let functor_inside = bound_functor_inside made in
  function
  | Known (Here (Functor applicable)) ->
      Known (Here (Functor (functor_inside applicable)))
  | (Known (Here (Plain _) | File _ | Headers _) | Unknown | Unusable _) as
    entry ->
      follow_alias made.becomes entry

(* A module type can have an alias of a parameter, which is then the argument. A
   module type of a parameter is the one that the argument has for it. *)
let with_arguments ~loaded ?around arguments ~pairs ~next_index =
  let made = nothing_made ~loaded ~next_index in
  let becomes, module_types =
    match around with
    | None -> (made.becomes, made.module_types)
    | Some ({ becomes; module_types; _ } : around) -> (becomes, module_types)
  in
  let becomes =
    List.fold ~init:becomes
      (fun becomes pair -> add_becomes ~loaded pair becomes)
      pairs
  in
  let becomes =
    {
      becomes with
      given_arguments =
        Instance_id.Map.union
          (fun _ given _around -> Some given)
          (Argument.of_parameters ~loaded arguments)
          becomes.given_arguments;
    }
    |> with_parameter
  in
  let module_types =
    pair_module_types ~loaded pairs
    |> List.fold ~init:module_types (fun module_types -> function
      | ({ declared; other; _ } : paired) :: _ ->
          Module_types.add declared.bodies other module_types
      | [] -> module_types)
  in
  { made with becomes; module_types }

let module_of_parameter = function
  | Module_of { result; base = _ } -> result
  | Reported -> failwith "a parameter that was reported"

let paired_arguments ~loaded =
  List.concat_map (fun ({ parameter; given; _ } : argument) ->
      pair_with ~loaded parameter (Loaded.at given loaded))

(* With an [application], [base] is what the body of a functor declares, or a
   module with a module type in there. Then a type keeps its symbol, which only
   gets the application, as each other application with the same arguments has
   the same type. *)
let rec instantiate_from (made : progress) base ~whole ~id ~owner ~symbols
    ~aliases =
  let index = made.next_index in
  let names =
    match (symbols, base.bodies) with
    | Kept, _ | Applied _, Instance { names = Of_parameter; _ } -> Of_parameter
    | (New | Kept_by_alias _ | Kept_for_types | Applied _), _ -> Own
  in
  let instantiate_known ({ symbol; kind; _ } as entity) name ~index =
    let new_symbol () = Symbol.make ~owner id ~index name in
    match symbols with
    | New -> Known { entity with symbol = new_symbol () }
    | Kept | Kept_by_alias _ -> Known entity
    | Kept_for_types -> (
        match kind with
        | Type | Constant -> Known entity
        | Function | Variable -> Known { entity with symbol = new_symbol () })
    | Applied { application; at = _ } -> (
        match (Symbol.Map.find_opt symbol made.becomes.names, names, kind) with
        | Some became, _, _ -> became
        (* The `fixed::order` of `module fixed = cell(int_ord);` in the body of
           another functor, where `cell` has `module order = elem;`. *)
        | None, Of_parameter, _ -> Known entity
        | None, Own, (Type | Constant) ->
            let application =
              Symbol.application symbol
              |> Option.fold ~none:application
                   ~some:(application_inside made.becomes ~outer:application)
            in
            Known { entity with symbol = Symbol.apply symbol application }
        | None, Own, (Function | Variable) ->
            Known { entity with symbol = new_symbol () })
  in
  let instantiate_entity name entry (entities, index) =
    match entry with
    | Known entity ->
        ( Names.add name (instantiate_known entity name ~index) entities,
          index + 1 )
    | Unknown | Unusable _ -> (Names.add name entry entities, index)
  in
  let instantiate_nested ({ modules; types; own_aliases; made } as inside)
      (name, kind, nested) =
    match kind with
    | Declared_module ->
        let owner = Symbol.Owner.inside owner name in
        let instance, made =
          instantiate_from made nested ~whole ~id ~owner ~symbols ~aliases
        in
        {
          inside with
          modules = Names.add name (Known (Here (Plain instance))) modules;
          made;
        }
    | Declared_functor functor_ -> (
        match symbols with
        | Kept | Kept_by_alias _ | Kept_for_types | Applied _ -> inside
        | New ->
            let instance, made = functor_from made functor_ ~whole ~id ~owner in
            let becomes =
              add_functor ~from:functor_ ~into:instance made.becomes
            in
            {
              inside with
              modules = Names.add name (Known (Here (Functor instance))) modules;
              made = { made with becomes };
            })
    | Alias alias ->
        let owner = Symbol.Owner.inside owner name in
        let followed = follow made.becomes alias in
        let module_, next_index =
          alias_from made followed alias ~id ~owner ~aliases
        in
        {
          inside with
          modules =
            Names.add name
              (place_entry ~loaded:made.loaded (Known (Plain module_)))
              modules;
          own_aliases =
            (match (followed, aliases) with
            | By_name_there _, Own_module -> String.Set.add name own_aliases
            | By_name_there _, (Same_module | Another_name) | Outside _, _ ->
                own_aliases);
          made = add_made ~from:nested ~into:module_ { made with next_index };
        }
    | Module_of_functor _ when is_made_again made nested -> inside
    | Module_of_functor { name } when is_shown_in_part made nested ->
        let owner = Symbol.Owner.inside owner name in
        let made =
          shown_in_part_from made nested ~whole ~id ~owner ~symbols ~aliases
        in
        { inside with made }
    | Module_of_functor { name } ->
        let owner = Symbol.Owner.inside owner name in
        let _, made =
          instantiate_from made nested ~whole ~id ~owner ~symbols ~aliases
        in
        { inside with made }
    | Nested_module_type ->
        let instance, made = module_type_from made nested ~whole ~id ~symbols in
        { inside with types = Names.add name (Known instance) types; made }
  in
  let entities, next_index =
    Names.fold instantiate_entity base.entities (Names.empty, index + 1)
  in
  let shares_modules =
    match symbols with
    | Kept_by_alias _ | Kept_for_types -> shares_modules base
    | New | Kept | Applied _ -> false
  in
  let { modules; types; own_aliases; made } =
    let inside =
      {
        modules = base.modules;
        types = base.module_types;
        own_aliases = String.Set.empty;
        made = { made with next_index };
      }
    in
    if shares_modules then inside
    else
      nested_in_order made whole base
      |> List.fold ~init:inside instantiate_nested
  in
  let modules, made = show_functors made modules ~whole ~id ~owner ~symbols in
  let result =
    {
      base with
      id;
      first_index = index;
      next_index = made.next_index;
      module_types = types;
      entities;
      modules = Names.map (bound_inside made) modules;
      undefined_modules =
        (if shares_modules then String.Set.empty
         else String.Set.union own_aliases (declared_in base ~symbols));
      alias_of =
        (match symbols with
        | Kept_by_alias { start } ->
            Some { module_ = place ~loaded:made.loaded base; start }
        | New | Kept | Kept_for_types | Applied _ -> None);
      applied_as = Option.map (applied_as_inside made) base.applied_as;
      bodies =
        Instance
          {
            instance = Instance_id.make id ~index;
            owner;
            names;
            applied =
              (match symbols with
              | Applied { application; _ } ->
                  Some (applied_with made.becomes ~application base)
              | New | Kept | Kept_by_alias _ | Kept_for_types -> None);
          };
    }
  in
  let becomes =
    add_becomes ~loaded:made.loaded
      { path = []; declared = base; other = result }
      made.becomes
  in
  (result, { made with becomes })

(* The functor that an instance has for one that its module type declares. In

     module type Collections {
         type Id;
         module sorted(elem : Ord<Key = Id>) : SetOf<Key = elem::Key>;
     }
     module c : Collections = coll;

   `c::sorted` has a parameter and a result of its own, which have the `c::Id`. *)
and functor_from made ({ functor_; takes; makes; around = _ } : applicable)
    ~whole ~id ~owner:inside_of =
  let made, takes = parameters_from made takes ~whole ~id in
  let functor_, made = declare_functor made functor_ ~id ~inside_of in
  let makes, made =
    instantiate_from made makes ~whole ~id
      ~owner:(owner_in_functor functor_)
      ~symbols:New ~aliases:Same_module
  in
  (({ functor_; takes; makes; around = None } : applicable), made)

and parameters_from made takes ~whole ~id =
  let parameter made = function
    | Reported -> (made, Reported)
    | Module_of { base; result } ->
        let base, made =
          if is_replaced made whole base then
            module_type_from made base ~whole ~id ~symbols:New
          else (base, made)
        in
        let instance, next_index =
          copy
            (nothing_made ~loaded:made.loaded ~next_index:made.next_index)
            base ~id
            ~owner:(Module_contents.owner result)
            ~symbols:New ~aliases:Own_module
        in
        ( add_made ~from:result ~into:instance { made with next_index },
          Module_of { base; result = instance } )
  in
  Iarray.fold_left_map parameter made takes

(* A new functor of the name of the given one, in the module [inside_of]. *)
and declare_functor made functor_ ~id ~inside_of =
  let index = made.next_index in
  let in_modules =
    match inside_of with
    | Functor { path; _ } -> path
    | In_file _ | Module _ | Module_type | Parameter _ | Application _ ->
        Symbol.Owner.path inside_of
  in
  let place : Symbol.Application.functor_place =
    match inside_of with
    | Parameter _ -> Declared_in_parameter { index }
    | Functor { functor_; _ } when Symbol.Application.is_of_parameter functor_
      ->
        Declared_in_parameter { index }
    | In_file _ | Module _ | Module_type | Functor _ | Application _ ->
        Declared_in_instance { index }
  in
  let written_in : Symbol.Application.written_in =
    match inside_of with
    | Functor { functor_; _ } -> Body_of functor_
    | In_file _ | Module _ | Module_type | Parameter _ | Application _ ->
        File_top
  in
  ( ({ functor_ with module_id = id; place; in_modules; written_in }
      : Symbol.Application.functor_),
    { made with next_index = index + 1 } )

(* Puts what an application has for each name of a functor of a parameter. See
   [shown_functor] in `module_contents_intf.ml`. *)
and show_functors made modules ~whole ~id ~owner ~symbols =
  match symbols with
  | New | Kept | Kept_by_alias _ | Kept_for_types -> (modules, made)
  | Applied { at; _ } ->
      let show name entry (modules, made) =
        match entry with
        | Known (Here (Functor ({ functor_; _ } as of_parameter))) -> (
            match
              functor_given made functor_ ~in_:(module_of_functor of_parameter)
            with
            | Some given ->
                let in_result, made =
                  shown_functor made of_parameter ~given ~whole ~id ~owner ~at
                in
                (Names.add name (Known (Here (Functor in_result))) modules, made)
            | None -> (modules, made))
        | Known (Here (Plain _) | File _ | Headers _) | Unknown | Unusable _ ->
            (modules, made)
      in
      Names.fold show modules (modules, made)

(* Two names for one functor of the body are one functor in the result. *)
and shown_functor made of_parameter ~given ~whole ~id ~owner ~at =
  let key = (of_parameter.functor_, module_of_functor of_parameter) in
  match Functors_in_modules.find_opt key made.shown_functors with
  | Some { in_result; _ } -> (in_result, made)
  | None ->
      let ({ in_result; _ } as shown), made =
        show_functor made of_parameter ~given
          ~in_module:
            (Option.map
               (fun ({ becomes; module_types; _ } as around : around) ->
                 (around, { made with becomes; module_types }))
               of_parameter.around)
          ~whole ~id ~owner ~at
      in
      let shown_functors =
        Functors_in_modules.add key shown made.shown_functors
      in
      (in_result, { made with shown_functors })

(* [in_module] is for one that the body names in a module, as `a::inner`: what made
   `a`, and what the names around `inner` are there. A functor in what `inner` makes
   is in that module too. *)
and show_functor made ({ functor_; takes; makes; around = _ } as of_parameter)
    ~given ~in_module ~whole ~id ~owner ~at =
  let in_module, named, made =
    match in_module with
    | None -> (None, takes, made)
    | Some (around, there) ->
        let there, takes =
          parameters_from
            { there with next_index = made.next_index }
            takes ~whole ~id
        in
        ( Some (around, there),
          takes,
          { made with next_index = there.next_index } )
  in
  let made, takes = parameters_from made named ~whole ~id in
  let functor_, made = declare_functor made functor_ ~id ~inside_of:owner in
  let owner = owner_in_functor functor_ in
  let (made_by : application), made =
    let argument parameter taken =
      Argument.make ~loaded:made.loaded ~parameter
        ~given:(module_of_parameter taken)
        ~at
    in
    apply_given made given
      (Iarray.map2 argument (Iarray.map module_of_parameter given.takes) takes
      |> Iarray.to_list)
      ~at ~id ~owner
  in
  let outside = made.shown_functors in
  let functor_inside made ~owner shown ~found =
    let ({ in_result; _ } as shown), made =
      show_functor made shown ~given:found ~in_module ~whole ~id ~owner ~at
    in
    let key = (shown.of_parameter.functor_, None) in
    ( in_result,
      {
        made with
        shown_functors = Functors_in_modules.add key shown made.shown_functors;
      } )
  in
  let makes, made =
    shown_in_part
      {
        (add_made ~from:makes ~into:made_by.result made) with
        shown_functors = Functors_in_modules.empty;
      }
      ~functor_:functor_inside ~owner ~shown:makes made_by.result
  in
  let in_result : applicable = { functor_; takes; makes; around = None } in
  ( {
      of_parameter;
      in_module =
        Option.map (fun (around, _) -> { takes = named; around }) in_module;
      in_result;
      made_by;
      inside = shown_in_order made.shown_functors;
    },
    { made with shown_functors = outside } )

and shown_in_order shown_functors =
  Functors_in_modules.bindings shown_functors
  |> List.map (fun (_, shown) -> shown)

(* What a functor in a module that is only shown in part is, where [found] is the
   one of that name in the whole module. *)
and functor_in_part ~whole ~id ~at made ~owner ({ functor_; _ } as shown) ~found
    =
  if not (Symbol.Application.is_of_parameter functor_) then
    (bound_functor_inside made shown, made)
  else if Symbol.Application.equal_functors functor_ found.functor_ then
    (found, made)
  else shown_functor made shown ~given:found ~whole ~id ~owner ~at

(* Makes the module [shown] of the body of a functor again, where it does not show
   all that it has (see [t.whole] in `module_contents_intf.ml`). It is made by a
   functor of a parameter, which is another functor now:

     module use(c : Collections) { module ints = c::sorted(int_ord); }
     module u = use(coll);

   `u::ints` is what `coll::sorted` makes of `int_ord`, but it has only the names
   of the `ints` in the body. *)
and shown_in_part_from made shown ~whole ~id ~owner ~symbols ~aliases =
  let with_hidden, made =
    match (functor_given_for made shown, shown.whole) with
    | Some functor_, _ -> apply_again made functor_ shown ~id ~owner ~symbols
    | None, Some with_hidden ->
        instantiate_from made with_hidden ~whole ~id ~owner ~symbols ~aliases
    | None, None -> failwith "a module that shows all that it has"
  in
  let result, made =
    shown_in_part
      (add_made ~from:shown ~into:with_hidden made)
      ~functor_:(functor_in_part ~whole ~id ~at:(applied_at symbols))
      ~owner ~shown with_hidden
  in
  add_made ~from:shown ~into:result made

and applied_at = function
  | Applied { at; _ } -> at
  | New | Kept | Kept_by_alias _ | Kept_for_types ->
      failwith "a module of a functor's body in an instance"

and apply_again made functor_ shown ~id ~owner ~symbols =
  let ({ arguments; made = made_as; _ } : applied_as) =
    match shown.applied_as with
    | Some applied_as -> applied_as_inside made applied_as
    | None -> failwith "a module of a functor's body that nothing makes"
  in
  let at = applied_at symbols in
  let argument taken (argument : argument) =
    { argument with parameter = module_of_parameter taken; at }
  in
  let (applied : application), made =
    apply_given ~made_as made functor_
      (Iarray.map2 argument functor_.takes (Iarray.of_list arguments)
      |> Iarray.to_list)
      ~at ~id ~owner
  in
  (applied.result, { made with applied_again = applied :: made.applied_again })

(* Applies [functor_], which an argument has. [made_as] is for a module that the
   body of a functor makes. *)
and apply_given ?made_as made { functor_; takes = _; makes; around } arguments
    ~at ~id ~owner =
  let ({ loaded; next_index; _ } : progress) = made in
  let application : Symbol.Application.t =
    Symbol.Application.make functor_ (List.map Argument.identity arguments)
  in
  let { result; applied_again; shown_functors; next_index } =
    apply ~loaded ?made_as makes ~around ~arguments ~application ~at ~id ~owner
      ~next_index
  in
  ( Module_contents.application ~loaded application ~contents:makes ~around
      ~arguments ~result ~applied_again ~shown_functors ~given_functors:[] ~at,
    { made with next_index } )

(* The instance of a module type inside [whole]. If it was made already, by
   another name for the module type, it is that one. *)
and module_type_from made base ~whole ~id ~symbols =
  match Module_types.find_opt base.bodies made.module_types with
  | Some instance -> (instance, made)
  | None ->
      let instance, made =
        instantiate_from made base ~whole ~id ~owner:Module_type
          ~symbols:
            (match symbols with
            | Kept_by_alias _ -> Kept_by_alias { start = None }
            | New | Kept | Kept_for_types | Applied _ -> New)
          ~aliases:Another_name
      in
      let module_types =
        Module_types.add base.bodies instance made.module_types
      in
      (instance, { made with module_types })

(* The module that an alias is in the instance, and the next free index.
   [followed] is what it stands for. *)
and alias_from made followed { start; _ } ~id ~owner ~aliases =
  let { loaded; next_index; becomes; _ } = made in
  match (aliases, followed) with
  | Same_module, (By_name_there module_ | Outside module_)
  | Own_module, Outside module_ ->
      (Loaded.at module_ loaded, next_index)
  | Another_name, (By_name_there module_ | Outside module_) ->
      let start =
        match Option.and_then (became becomes) start with
        | Some _ as made -> made
        | None -> start
      in
      copy
        (nothing_made ~loaded ~next_index)
        (Loaded.at module_ loaded) ~id ~owner
        ~symbols:(Kept_by_alias { start })
        ~aliases
  | Own_module, By_name_there module_ ->
      copy
        (nothing_made ~loaded ~next_index)
        (Loaded.at module_ loaded) ~id ~owner ~symbols:Kept_for_types ~aliases

and copy made module_ ~id ~owner ~symbols ~aliases =
  let instance, { next_index; _ } =
    instantiate_from made module_ ~whole:module_ ~id ~owner ~symbols ~aliases
  in
  (instance, next_index)

and apply ~loaded ?made_as contents ~around ~arguments ~application ~at ~id
    ~owner ~next_index =
  let pairs = paired_arguments ~loaded arguments in
  let module_ = Instance_id.make id ~index:next_index in
  let applying =
    {
      application;
      made = Option.value made_as ~default:module_;
      module_;
      made_in =
        (match (owner : Symbol.Owner.t) with
        | Functor { functor_; _ } -> Some functor_
        | In_file _ | Module _ | Module_type | Parameter _ | Application _ ->
            None);
      arguments;
      around;
    }
  in
  let whole = with_hidden contents in
  let result, made =
    instantiate_from
      {
        (with_arguments ~loaded ?around arguments ~pairs ~next_index) with
        applying = Some applying;
      }
      whole ~whole ~id ~owner
      ~symbols:(Applied { application; at })
      ~aliases:Same_module
  in
  let result, { next_index; applied_again; shown_functors; _ } =
    match contents.whole with
    | None -> (result, made)
    | Some _ ->
        shown_in_part made
          ~functor_:(functor_in_part ~whole ~id ~at)
          ~owner ~shown:contents result
  in
  let applied_as =
    match result.applied_as with
    (* What `u::pick` makes is what `coll::sorted` does. *)
    | Some applied_as -> { applied_as with made = applying.made }
    | None ->
        {
          arguments;
          functor_in =
            Option.map (fun ({ module_; _ } : around) -> module_) around;
          made = applying.made;
        }
  in
  {
    result = { result with applied_as = Some applied_as };
    applied_again = List.rev applied_again;
    shown_functors = shown_in_order shown_functors;
    next_index;
  }

let apply ~loaded = apply ~loaded ?made_as:None

let make ~loaded ?(arguments = []) base ~id ~owner ~next_index =
  let instance, next_index =
    copy
      (with_arguments ~loaded arguments
         ~pairs:(paired_arguments ~loaded arguments)
         ~next_index)
      base ~id ~owner ~symbols:New ~aliases:(aliases_with_owner owner)
  in
  { instance; next_index }

let alias ~loaded { module_; start } ~id ~next_index =
  let instance, next_index =
    copy
      (nothing_made ~loaded ~next_index)
      (Loaded.at module_ loaded) ~id ~owner:Module_type
      ~symbols:(Kept_by_alias { start })
      ~aliases:Another_name
  in
  { instance; next_index }

(* Every module type in [base] and in the modules that it declares. *)
let module_types_of ~loaded base =
  pair_with ~loaded base base
  |> List.concat_map (fun ({ declared; _ } : paired) ->
      known_module_types declared |> List.map snd)

(* The module types are not made again if they are there from the start. *)
let of_parameter ~loaded parameter ~id ~owner ~next_index =
  let module_types =
    module_types_of ~loaded parameter
    |> List.fold ~init:Module_types.empty (fun made (module_type : t) ->
        Module_types.add module_type.bodies module_type made)
  in
  let instance, { next_index; _ } =
    instantiate_from
      { (nothing_made ~loaded ~next_index) with module_types }
      parameter ~whole:parameter ~id ~owner ~symbols:Kept ~aliases:Own_module
  in
  { instance; next_index }
