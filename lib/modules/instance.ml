open Module_contents
module Instance_id = Symbol.Instance_id

type made = { instance : t; next_index : int }
type becomes = t Instance_id.Map.t

(* An alias sees only what is above it. So the declared modules are made in the
   order in which they are written, and each alias finds its own in [becomes]. *)
type progress = { next_index : int; becomes : becomes }

let declared_in_order m =
  let instance_of name =
    match Names.find_opt name m.modules with
    | Some (Known (Plain ({ bodies = Instance { instance; _ }; _ } as nested)))
      ->
        Some (instance, (name, nested))
    | Some (Known (Plain { bodies = Of_file | Written_in _; _ })) ->
        failwith "a declared module that is not an instance"
    | Some (Known (Functor _)) -> failwith "a functor that has no body"
    | Some (Unknown | Not_implemented _) | None -> None
  in
  String.Set.elements m.undefined_modules
  |> List.filter_map instance_of
  |> List.sort (fun (a, _) (b, _) -> Instance_id.compare a b)
  |> List.map snd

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

let rec instantiate_from (made : progress) base ~id ~owner =
  let index = made.next_index in
  let instantiate_entity name entry (entities, index) =
    match entry with
    | Known entity ->
        let symbol = Symbol.make ~owner id ~index name in
        (Names.add name (Known { entity with symbol }) entities, index + 1)
    | Unknown | Not_implemented _ -> (Names.add name entry entities, index)
  in
  let instantiate_module (modules, made) (name, nested) =
    let instance, made =
      instantiate_from made nested ~id ~owner:(Symbol.Owner.inside owner name)
    in
    (Names.add name (Known (Plain instance)) modules, made)
  in
  let entities, next_index =
    Names.fold instantiate_entity base.entities (Names.empty, index + 1)
  in
  let modules, made =
    declared_in_order base
    |> List.fold
         ~init:(base.modules, { made with next_index })
         instantiate_module
  in
  let instantiate_module_type name (module_types, made) =
    match Names.find name module_types with
    | Known nested ->
        let instance, made =
          instantiate_from made nested ~id ~owner:Module_type
        in
        (Names.add name (Known instance) module_types, made)
    | Unknown | Not_implemented _ -> (module_types, made)
  in
  let module_types, made =
    String.Set.fold instantiate_module_type base.own_module_types
      (base.module_types, made)
  in
  let result =
    {
      base with
      id;
      next_index = made.next_index;
      module_types;
      entities;
      modules = Names.map (follow_alias made.becomes) modules;
      bodies = Instance { instance = Instance_id.make id ~index; owner };
    }
  in
  let becomes = add_becomes ~from:base ~into:result made.becomes in
  (result, { made with becomes })

let make base ~id ~owner ~next_index =
  let instance, { next_index; _ } =
    instantiate_from
      { next_index; becomes = Instance_id.Map.empty }
      base ~id ~owner
  in
  { instance; next_index }
