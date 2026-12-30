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

(* Which symbols the names of an instance have. In what an application makes, a
   name of a parameter is the one that is [given] for it in the argument. *)
type symbols =
  | New
  | Kept
  | Applied of {
      application : Symbol.Application.t;
      given : entity entry Symbol.Map.t;
    }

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
  let with_type (name, entry) =
    match entry with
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
  @ List.filter_map with_type (Names.bindings base.modules)
  @ List.filter_map module_type (Names.bindings base.module_types)
  |> List.sort compare

let is_made_again { becomes; _ } nested =
  match nested.bodies with
  | Instance { instance; _ } -> Instance_id.Map.mem instance becomes
  | Of_file | Written_in _ -> false

(* With an [application], [base] is what the body of a functor declares, or a
   module with a module type in there. Then a type keeps its symbol, which only
   gets the application, as each other application with the same arguments has
   the same type. *)
let rec instantiate_from (made : progress) base ~whole ~id ~owner ~symbols =
  let index = made.next_index in
  let instantiate_known ({ symbol; kind; _ } as entity) name ~index =
    let new_symbol () = Symbol.make ~owner id ~index name in
    match symbols with
    | New -> Known { entity with symbol = new_symbol () }
    | Kept -> Known entity
    | Applied { application; given } -> (
        match (Symbol.Map.find_opt symbol given, kind) with
        | Some argument, _ -> argument
        | None, (Type | Constant) ->
            Known { entity with symbol = Symbol.apply symbol application }
        | None, (Function | Variable) ->
            Known { entity with symbol = new_symbol () })
  in
  let instantiate_entity name entry (entities, index) =
    match entry with
    | Known entity ->
        ( Names.add name (instantiate_known entity name ~index) entities,
          index + 1 )
    | Unknown | Not_implemented _ -> (Names.add name entry entities, index)
  in
  let instantiate_nested (modules, module_types, made) (name, kind, nested) =
    match kind with
    | Declared_module ->
        let owner = Symbol.Owner.inside owner name in
        let instance, made =
          instantiate_from made nested ~whole ~id ~owner ~symbols
        in
        (Names.add name (Known (Plain instance)) modules, module_types, made)
    | Module_with_type _ when is_made_again made nested ->
        (modules, module_types, made)
    | Module_with_type { name } ->
        let owner = Symbol.Owner.inside owner name in
        let _, made = instantiate_from made nested ~whole ~id ~owner ~symbols in
        (modules, module_types, made)
    | Nested_module_type ->
        let instance, made = module_type_from made nested ~whole ~id in
        (modules, Names.add name (Known instance) module_types, made)
  in
  let entities, next_index =
    Names.fold instantiate_entity base.entities (Names.empty, index + 1)
  in
  let modules, module_types, made =
    nested_in_order made whole base
    |> List.fold
         ~init:(base.modules, base.module_types, { made with next_index })
         instantiate_nested
  in
  let result =
    {
      base with
      id;
      first_index = index;
      next_index = made.next_index;
      module_types;
      entities;
      modules = Names.map (follow_alias made.becomes) modules;
      bodies =
        Instance
          {
            instance = Instance_id.make id ~index;
            owner;
            names =
              (match (symbols, base.bodies) with
              | Kept, _ | Applied _, Instance { names = Of_parameter; _ } ->
                  Of_parameter
              | (New | Applied _), _ -> Own);
            applied =
              (match symbols with
              | Applied { application; _ } ->
                  Some { application; of_ = base.bodies }
              | New | Kept -> None);
          };
    }
  in
  let becomes = add_becomes ~from:base ~into:result made.becomes in
  (result, { made with becomes })

(* The instance of a module type inside [whole]. If it was made already, by
   another name for the module type, it is that one. *)
and module_type_from made base ~whole ~id =
  match Written.find_opt base.bodies made.module_types with
  | Some instance -> (instance, made)
  | None ->
      let instance, made =
        instantiate_from made base ~whole ~id ~owner:Module_type ~symbols:New
      in
      let module_types = Written.add base.bodies instance made.module_types in
      (instance, { made with module_types })

let make base ~id ~owner ~next_index =
  let instance, { next_index; _ } =
    instantiate_from
      {
        next_index;
        becomes = Instance_id.Map.empty;
        module_types = Written.empty;
      }
      base ~whole:base ~id ~owner ~symbols:New
  in
  { instance; next_index }

(* Every module type in [base] and in the modules that it declares. *)
let module_types_of base =
  pair_with base base
  |> List.concat_map (fun ({ declared; _ } : paired) ->
      Names.bindings declared.module_types)
  |> List.filter_map (function
    | _, Known module_type -> Some module_type
    | _, (Unknown | Not_implemented _) -> None)

(* The module types are not made again if they are there from the start. *)
let of_parameter parameter ~id ~owner ~next_index =
  let module_types =
    module_types_of parameter
    |> List.fold ~init:Written.empty (fun made (module_type : t) ->
        Written.add module_type.bodies module_type made)
  in
  let instance, { next_index; _ } =
    instantiate_from
      { next_index; becomes = Instance_id.Map.empty; module_types }
      parameter ~whole:parameter ~id ~owner ~symbols:Kept
  in
  { instance; next_index }

let add_given given ({ declared; other; _ } : paired) =
  let add name entry given =
    match (entry, Names.find_opt name other.entities) with
    | Known { symbol; _ }, Some argument -> Symbol.Map.add symbol argument given
    | Known _, None | (Unknown | Not_implemented _), _ -> given
  in
  Names.fold add declared.entities given

(* A module type can have an alias of a parameter, which is then the argument. A
   module type of a parameter is the one that the argument has for it. *)
let apply contents ~arguments ~application ~id ~owner ~next_index =
  let given ({ parameter; given; _ } : argument) = pair_with parameter given in
  let pairs = List.concat_map given arguments in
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
  let given = List.fold ~init:Symbol.Map.empty add_given pairs in
  let instance, { next_index; _ } =
    instantiate_from
      { next_index; becomes; module_types }
      contents ~whole:contents ~id ~owner
      ~symbols:(Applied { application; given })
  in
  { instance; next_index }
