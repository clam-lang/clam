open Module_contents
module Instance_id = Symbol.Instance_id
module Module_id = Symbol.Module_id

type made = { instance : t; next_index : int }
type becomes = t Instance_id.Map.t

(* By where a module type is written, or which instance it is. *)
module Written = Map.Make (struct
  type t = bodies

  let compare = Stdlib.compare
end)

(* An alias sees only what is above it. So what is in a module type is made in the
   order in which it is written, and each alias finds its own in [becomes] or in
   [module_types]. *)
type progress = {
  next_index : int;
  becomes : becomes;
  module_types : t Written.t;
}

let nothing_made ~next_index =
  { next_index; becomes = Instance_id.Map.empty; module_types = Written.empty }

(* Which symbols the names of an instance have. In what an application makes, a
   name of a parameter is the one that is [given] for it in the argument. *)
type symbols =
  | New
  | Kept
  | Kept_by_alias of { start : t option }
      (** which is another name for the same module, by a path that starts at
          [start] *)
  | Kept_for_types  (** and for constants *)
  | Applied of {
      application : Symbol.Application.t;
      given : entity entry Symbol.Map.t;
    }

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
  | File | Module _ | Functor _ | Application _ -> Same_module

let follow_alias becomes = function
  | Known (Plain { bodies = Instance { instance; _ }; _ }) as entry ->
      Instance_id.Map.find_opt instance becomes
      |> Option.fold ~none:entry ~some:(fun made -> Known (Plain made))
  | (Known (Plain _ | Functor _) | Unknown | Not_implemented _) as entry ->
      entry

let add_becomes ~from ~into becomes =
  match from.bodies with
  | Instance { instance; _ } -> Instance_id.Map.add instance into becomes
  | Of_file | Written_in _ -> becomes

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

type nested =
  | Declared_module
  | Alias of alias  (** `module again = order;` in a module type *)
  | Module_with_type of { name : string }
      (** `module name : S = b;` in the body of a functor *)
  | Nested_module_type

(* A module with a module type in the body of a functor is another one in each
   application. An alias of it has another name than this. *)
let name_in_functor made =
  match made.bodies with
  | Instance { owner = Functor { path; _ }; _ } -> (
      match List.rev path with [] -> None | name :: _ -> Some name)
  | Instance _ | Of_file | Written_in _ -> None

(* The modules and the module types in [base] that are made again, in the order in
   which they are written: each starts with the first index that was free there.
   One that declares nothing takes no index, and comes before what has the same
   one. Several names for a module with a module type give it several times. *)
let nested_in_order (made : progress) whole base =
  let module_ name =
    match Names.find_opt name base.modules with
    | Some (Known (Plain ({ bodies = Instance _; _ } as nested))) ->
        Some (name, Declared_module, nested)
    | Some (Known (Plain { bodies = Of_file | Written_in _; _ })) ->
        failwith "a declared module that is not an instance"
    | Some (Known (Functor _)) -> failwith "a functor that has no body"
    | Some (Unknown | Not_implemented _) | None -> None
  in
  let bound (name, entry) =
    match entry with
    | Known (Plain ({ alias_of = Some alias; _ } as nested)) ->
        Some (name, Alias alias, nested)
    | Known (Plain nested)
      when is_made_in whole nested
           && not (String.Set.mem name base.undefined_modules) ->
        name_in_functor nested
        |> Option.map (fun own_name ->
            (name, Module_with_type { name = own_name }, nested))
    | Known (Plain _ | Functor _) | Unknown | Not_implemented _ -> None
  in
  let module_type (name, entry) =
    match entry with
    | Known nested
      when is_made_in whole nested
           || Written.mem nested.bodies made.module_types ->
        Some (name, Nested_module_type, nested)
    | Known _ | Unknown | Not_implemented _ -> None
  in
  let place (_, _, { first_index; bodies; _ }) =
    match bodies with
    | Written_in { span; _ } -> (first_index, span.start)
    | Of_file | Instance _ -> (first_index, Int.max_int)
  in
  let compare a b =
    let index, start = place a and other_index, other_start = place b in
    match Int.compare index other_index with
    | 0 -> Int.compare start other_start
    | order -> order
  in
  List.filter_map module_ (String.Set.elements base.undefined_modules)
  @ List.filter_map bound (Names.bindings base.modules)
  @ List.filter_map module_type (Names.bindings base.module_types)
  |> List.sort compare

let is_made_again { becomes; _ } nested =
  match nested.bodies with
  | Instance { instance; _ } -> Instance_id.Map.mem instance becomes
  | Of_file | Written_in _ -> false

let made_from becomes module_ =
  match module_.bodies with
  | Instance { instance; _ } -> Instance_id.Map.find_opt instance becomes
  | Of_file | Written_in _ -> None

(* What an alias stands for in the instance of a module type. With

     module type In {
         module shape = lib::shape;       Outside, `lib::shape`
         module again = shape;            By_name_there, `lib::shape`
     }

   an `e::In` can have an alias of a module in `e`. That is outside too. *)
type followed = By_name_there of t | Outside of t

let rec follow becomes ({ module_; start } : alias) =
  let starts_there = Option.and_then (made_from becomes) start in
  let followed =
    match (made_from becomes module_, module_.alias_of) with
    | Some made, _ -> By_name_there made
    | None, Some alias -> follow becomes alias
    | None, None -> Outside module_
  in
  match (followed, starts_there) with
  | Outside module_, Some _ -> By_name_there module_
  | (By_name_there _ | Outside _), _ -> followed

(* Whether a copy of [module_] has the modules inside it, and not copies of
   those. It is so for a file, and for all that is no part of a module type. *)
let shares_modules module_ =
  match module_.bodies with
  | Of_file
  | Instance { owner = File | Module _ | Functor _ | Application _; _ } ->
      true
  | Instance { owner = Parameter _ | Module_type; _ } | Written_in _ -> false

(* Says that [from] is [into], with each module and module type in it, so that
   what is made next finds them. *)
let rec add_made ~from ~into made =
  let module_type name entry module_types =
    match (entry, find_module_type name into) with
    | Known from, Some (Known into) -> Written.add from.bodies into module_types
    | (Known _ | Unknown | Not_implemented _), _ -> module_types
  in
  let module_ name entry made =
    match (entry, find_module name into) with
    | ( Known (Plain ({ bodies = Instance _; _ } as nested)),
        Some (Known (Plain into)) )
      when Option.is_some nested.alias_of
           || String.Set.mem name from.undefined_modules ->
        add_made ~from:nested ~into made
    | (Known _ | Unknown | Not_implemented _), _ -> made
  in
  {
    made with
    becomes = add_becomes ~from ~into made.becomes;
    module_types = Names.fold module_type from.module_types made.module_types;
  }
  |> Names.fold module_ from.modules

(* The modules and the module types of an instance, while they are made. *)
type inside = {
  modules : module_ entry Names.t;
  types : t entry Names.t;
  own_aliases : String.Set.t;
      (** the aliases that are modules of their own in a parameter *)
  made : progress;
}

(* What an application in the body of a functor is, once that is applied. Its
   arguments are parameters, or modules from outside of the functor:

     module map(elem : Ord) { module keys = sorted(elem); }
     module a = map(int_ord);                                  sorted(int_ord) *)
let application_inside becomes ~outer inner =
  Symbol.Application.inside inner ~outer ~argument:(fun argument ->
      match argument.identity with
      | Parameter instance ->
          Instance_id.Map.find instance becomes |> Argument.of_module
      | File _ | C_headers _ | Module _ -> argument)

(* What makes the module that [base] is in the body of a functor, once that is
   applied, by [application]. For the `keys` above it is `sorted(int_ord)`, and
   not `map(int_ord)`. *)
let applied_with becomes ~application base =
  match base.bodies with
  | Instance { applied = Some { application = inner; of_ }; _ } ->
      { application = application_inside becomes ~outer:application inner; of_ }
  | Instance { applied = None; _ } | Of_file | Written_in _ ->
      { application; of_ = base.bodies }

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
    | Applied { application; given } -> (
        match (Symbol.Map.find_opt symbol given, names, kind) with
        | Some argument, _, _ -> argument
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
    | Unknown | Not_implemented _ -> (Names.add name entry entities, index)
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
          modules = Names.add name (Known (Plain instance)) modules;
          made;
        }
    | Alias alias ->
        let owner = Symbol.Owner.inside owner name in
        let followed = follow made.becomes alias in
        let module_, next_index =
          alias_from made followed alias ~id ~owner ~aliases
        in
        {
          inside with
          modules = Names.add name (Known (Plain module_)) modules;
          own_aliases =
            (match (followed, aliases) with
            | By_name_there _, Own_module -> String.Set.add name own_aliases
            | By_name_there _, (Same_module | Another_name) | Outside _, _ ->
                own_aliases);
          made = add_made ~from:nested ~into:module_ { made with next_index };
        }
    | Module_with_type _ when is_made_again made nested -> inside
    | Module_with_type { name } ->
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
  let result =
    {
      base with
      id;
      first_index = index;
      next_index = made.next_index;
      module_types = types;
      entities;
      modules = Names.map (follow_alias made.becomes) modules;
      undefined_modules =
        (if shares_modules then String.Set.empty
         else String.Set.union own_aliases base.undefined_modules);
      alias_of =
        (match symbols with
        | Kept_by_alias { start } -> Some { module_ = base; start }
        | New | Kept | Kept_for_types | Applied _ -> None);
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
  let becomes = add_becomes ~from:base ~into:result made.becomes in
  (result, { made with becomes })

(* The instance of a module type inside [whole]. If it was made already, by
   another name for the module type, it is that one. *)
and module_type_from made base ~whole ~id ~symbols =
  match Written.find_opt base.bodies made.module_types with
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
      let module_types = Written.add base.bodies instance made.module_types in
      (instance, { made with module_types })

(* The module that an alias is in the instance, and the next free index.
   [followed] is what it stands for. *)
and alias_from made followed { start; _ } ~id ~owner ~aliases =
  let { next_index; becomes; _ } = made in
  match (aliases, followed) with
  | Same_module, (By_name_there module_ | Outside module_)
  | Own_module, Outside module_ ->
      (module_, next_index)
  | Another_name, (By_name_there module_ | Outside module_) ->
      let start =
        match Option.and_then (made_from becomes) start with
        | Some _ as made -> made
        | None -> start
      in
      copy (nothing_made ~next_index) module_ ~id ~owner
        ~symbols:(Kept_by_alias { start })
        ~aliases
  | Own_module, By_name_there module_ ->
      copy (nothing_made ~next_index) module_ ~id ~owner ~symbols:Kept_for_types
        ~aliases

and copy made module_ ~id ~owner ~symbols ~aliases =
  let instance, { next_index; _ } =
    instantiate_from made module_ ~whole:module_ ~id ~owner ~symbols ~aliases
  in
  (instance, next_index)

(* A module type can have an alias of a parameter, which is then the argument. A
   module type of a parameter is the one that the argument has for it. *)
let with_arguments pairs ~next_index =
  let becomes =
    List.fold ~init:Instance_id.Map.empty
      (fun becomes ({ declared; other; _ } : paired) ->
        add_becomes ~from:declared ~into:other becomes)
      pairs
  in
  let module_types =
    pair_module_types pairs
    |> List.fold ~init:Written.empty (fun module_types -> function
      | ({ declared; other; _ } : paired) :: _ ->
          Written.add declared.bodies other module_types
      | [] -> module_types)
  in
  { next_index; becomes; module_types }

let paired_arguments =
  List.concat_map (fun ({ parameter; given; _ } : argument) ->
      pair_with parameter given)

let make ?(arguments = []) base ~id ~owner ~next_index =
  let instance, next_index =
    copy
      (with_arguments (paired_arguments arguments) ~next_index)
      base ~id ~owner ~symbols:New ~aliases:(aliases_with_owner owner)
  in
  { instance; next_index }

let alias { module_; start } ~id ~next_index =
  let instance, next_index =
    copy (nothing_made ~next_index) module_ ~id ~owner:Module_type
      ~symbols:(Kept_by_alias { start })
      ~aliases:Another_name
  in
  { instance; next_index }

(* Every module type in [base] and in the modules that it declares. *)
let module_types_of base =
  pair_with base base
  |> List.concat_map (fun ({ declared; _ } : paired) ->
      known_module_types declared |> List.map snd)

(* The module types are not made again if they are there from the start. *)
let of_parameter parameter ~id ~owner ~next_index =
  let module_types =
    module_types_of parameter
    |> List.fold ~init:Written.empty (fun made (module_type : t) ->
        Written.add module_type.bodies module_type made)
  in
  let instance, { next_index; _ } =
    instantiate_from
      { (nothing_made ~next_index) with module_types }
      parameter ~whole:parameter ~id ~owner ~symbols:Kept ~aliases:Own_module
  in
  { instance; next_index }

let add_given given ({ declared; other; _ } : paired) =
  let add name entry given =
    match (entry, Names.find_opt name other.entities) with
    | Known { symbol; _ }, Some argument -> Symbol.Map.add symbol argument given
    | Known _, None | (Unknown | Not_implemented _), _ -> given
  in
  Names.fold add declared.entities given

let apply contents ~arguments ~application ~id ~owner ~next_index =
  let pairs = paired_arguments arguments in
  let given = List.fold ~init:Symbol.Map.empty add_given pairs in
  let instance, { next_index; _ } =
    instantiate_from
      (with_arguments pairs ~next_index)
      contents ~whole:contents ~id ~owner
      ~symbols:(Applied { application; given })
      ~aliases:Same_module
  in
  { instance; next_index }
