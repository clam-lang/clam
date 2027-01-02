open Module_contents
open Errors
module Instance_id = Symbol.Instance_id

type awaited = { instances : Instance_id.Set.t; functors : Functor_set.t }
type definitions = { defined_as : becomes; awaited : awaited }

let nothing_awaited =
  { instances = Instance_id.Set.empty; functors = Functor_set.empty }

let nothing_declared () =
  { defined_as = Instance.nothing_becomes (); awaited = nothing_awaited }

let await ~loaded declared definitions =
  pair_with ~loaded declared declared
  |> List.fold ~init:definitions (fun definitions (pair : paired) ->
      let definitions =
        match pair.declared.bodies with
        | Of_file | Written_in _ | Module_body _ -> definitions
        | Instance { instance; _ } ->
            let { defined_as; awaited } = definitions in
            {
              defined_as =
                {
                  defined_as with
                  instances =
                    Instance_id.Map.remove instance defined_as.instances;
                };
              awaited =
                {
                  awaited with
                  instances = Instance_id.Set.add instance awaited.instances;
                };
            }
      in
      paired_functors ~loaded pair
      |> List.fold ~init:definitions
           (fun
             { defined_as; awaited }
             ({ declared = { functor_; _ }; _ } : paired_functor)
           ->
             {
               defined_as =
                 {
                   defined_as with
                   functors = Functor_map.remove functor_ defined_as.functors;
                   made_inside = Symbol.Application.nothing_made_inside ();
                 };
               awaited =
                 {
                   awaited with
                   functors = Functor_set.add functor_ awaited.functors;
                 };
             }))

(* Says that each module and functor of [pairs] is the one that it is paired with. *)
let define_pairs ~loaded pairs definitions =
  let no_longer_awaited ({ instances; functors } : awaited) (pair : paired) =
    {
      instances =
        (match pair.declared.bodies with
        | Instance { instance; _ } -> Instance_id.Set.remove instance instances
        | Of_file | Written_in _ | Module_body _ -> instances);
      functors =
        paired_functors ~loaded pair
        |> List.fold ~init:functors
             (fun functors ({ declared; _ } : paired_functor) ->
               Functor_set.remove declared.functor_ functors);
    }
  in
  pairs
  |> List.fold ~init:definitions (fun { defined_as; awaited } pair ->
      {
        defined_as = Instance.add_becomes ~loaded pair defined_as;
        awaited = no_longer_awaited awaited pair;
      })

let define ~loaded ~declared ~implementation =
  define_pairs ~loaded (pair_with ~loaded declared implementation)

let with_modules_around around definitions =
  match around with
  | None -> definitions
  | Some
      ({
         becomes =
           { instances; functors; given_arguments; names; made_inside = _ };
         _;
       } :
        around) ->
      let of_around _ around _ = Some around in
      let { defined_as; _ } = definitions in
      {
        definitions with
        defined_as =
          {
            instances =
              Instance_id.Map.union of_around instances defined_as.instances;
            functors = Functor_map.union of_around functors defined_as.functors;
            given_arguments =
              Instance_id.Map.union of_around given_arguments
                defined_as.given_arguments;
            names = Symbol.Map.union of_around names defined_as.names;
            made_inside = Symbol.Application.nothing_made_inside ();
          };
      }

let follow ~loaded { defined_as; _ } module_ =
  let rec from ~seen module_ =
    let id = instance_id module_ in
    match
      ( id,
        Option.and_then
          (Fun.flip Instance_id.Map.find_opt defined_as.instances)
          id
        |> Option.map (fun next -> Loaded.at next loaded) )
    with
    | None, _ | _, None -> module_
    | Some _, Some next when same_declaration next module_ -> module_
    | Some id, Some _ when Instance_id.Set.mem id seen ->
        failwith "a module that is defined as itself"
    | Some id, Some next -> from ~seen:(Instance_id.Set.add id seen) next
  in
  from ~seen:Instance_id.Set.empty module_

let follow_functor { defined_as; _ } functor_ =
  let rec from ~seen (functor_ : applicable) =
    let id = functor_.functor_ in
    match Instance.functor_became defined_as functor_ with
    | None -> functor_
    | Some next when Symbol.Application.equal_functors next.functor_ id ->
        functor_
    | Some _ when Functor_set.mem id seen ->
        failwith "a functor that is defined as itself"
    | Some next -> from ~seen:(Functor_set.add id seen) next
  in
  from ~seen:Functor_set.empty functor_

type unmatched = { missing : string list; differing : Diagnostic.t list }

type compared = {
  loaded : Loaded.t;
  pairs : paired list;
  of_module_type : paired list;
      (** what the module type declares, each with itself *)
  definitions : definitions;
  matched : definitions Lazy.t;
      (** [definitions], and that each module of the module type is the one that
          the module has for it *)
}
(** The modules that a name can stand for on the two sides. *)

let nothing_compared ~loaded definitions =
  {
    loaded;
    pairs = [];
    of_module_type = [];
    definitions;
    matched = Lazy.from_val definitions;
  }

(* For what is in [wanted], where [pairs] is that with the one it is compared
   with. *)
let compared_inside { loaded; pairs; of_module_type; definitions; matched }
    wanted inner =
  {
    loaded;
    pairs = inner @ pairs;
    of_module_type = pair_with ~loaded wanted wanted @ of_module_type;
    definitions;
    matched = Lazy.map (define_pairs ~loaded inner) matched;
  }

let written_path path name = String.concat "::" (path @ [ name ])

let match_entity ~asked_by span ~path implementation unmatched name entry =
  let found = find name implementation in
  let name = written_path path name in
  match (entry, found) with
  | (Unknown | Unusable _), _ | _, Some Unknown -> unmatched
  | Known (wanted : entity), Some (Known found) when wanted.kind = found.kind ->
      unmatched
  | Known wanted, Some (Known found) ->
      let diagnostic =
        kind_not_as_asked ~asked_by name span ~wanted:wanted.kind
          ~found:found.kind
      in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Known _, Some (Unusable reason) ->
      let diagnostic = unusable reason span in
      { unmatched with differing = diagnostic :: unmatched.differing }
  | Known _, None -> { unmatched with missing = name :: unmatched.missing }

(* What a module type binds with `=` has to be that same module, and an alias of
   one that it declares has to be what that one is matched with:

     module type Outer {                  // a.clm
         module inner : Inner;            module inner = #include "shape";
         module again = inner;            module again = inner;
     }

   `again` in `a` is `shape`, which is right as `inner` is `shape` too. If `a`
   has no `inner`, then that is the error, and not `again`. One that this file has
   still to define can be any module. *)
let same_binding
    {
      loaded;
      pairs;
      of_module_type;
      definitions = { awaited; _ } as definitions;
      _;
    } wanted found =
  let is_awaited = function
    | Known (Plain { bodies = Instance { instance; _ }; _ }) ->
        Instance_id.Set.mem instance awaited.instances
    | Known (Functor { functor_; _ }) ->
        Functor_set.mem functor_ awaited.functors
    | Known (Plain _) | Unknown | Unusable _ -> false
  in
  let real = function
    | Known (Plain module_) ->
        Known (Plain (follow ~loaded definitions (aliased ~loaded module_)))
    | Known (Functor functor_) ->
        Known (Functor (follow_functor definitions functor_))
    | (Unknown | Unusable _) as entry -> entry
  in
  let same_module a b =
    let a = real a and b = real b in
    is_awaited a || is_awaited b || same_module a b
  in
  let matched_with wanted =
    pairs
    |> List.find_map (fun { declared; other; _ } ->
        if same_declaration declared wanted then Some other else None)
  in
  let is_declared wanted =
    List.exists
      (fun ({ declared; _ } : paired) -> same_declaration declared wanted)
      of_module_type
  in
  let functor_matched_with wanted pairs =
    List.concat_map (paired_functors ~loaded) pairs
    |> List.find_map (fun ({ declared; other; _ } : paired_functor) ->
        if Symbol.Application.equal_functors declared.functor_ wanted then
          Some other
        else None)
  in
  match wanted with
  | Known (Plain wanted_module) -> (
      let wanted_module = aliased ~loaded wanted_module in
      match matched_with wanted_module with
      | Some other -> same_module (Known (Plain other)) found
      | None -> is_declared wanted_module || same_module wanted found)
  | Known (Functor { functor_; _ }) -> (
      match functor_matched_with functor_ pairs with
      | Some other -> same_module (Known (Functor other)) found
      | None ->
          Option.is_some (functor_matched_with functor_ of_module_type)
          || same_module wanted found)
  | Unknown | Unusable _ -> same_module wanted found

(* Whether [wanted] is an alias by the name of another module in the module type,
   and [found] is of a parameter, where such an alias is a module of its own. *)
let is_own_in_parameter wanted found =
  let is_in_module_type = function
    | Here { bodies = Instance { owner = Module_type; _ }; _ } -> true
    | Here { bodies = Instance _ | Of_file | Written_in _ | Module_body _; _ }
    | File _ | Headers _ ->
        false
  in
  match (wanted, found) with
  | ( Known (Plain { alias_of = Some { module_; start }; _ }),
      Known
        (Plain
           {
             bodies =
               ( Instance { owner = Parameter _; _ }
               | Instance { names = Of_parameter; _ } );
             _;
           }) ) ->
      is_in_module_type module_ || Option.exists is_in_module_type start
  | (Known _ | Unknown | Unusable _), _ -> false

let match_binding ~asked_by compared span ~path implementation unmatched name
    wanted =
  let found = find_module ~loaded:compared.loaded name implementation in
  let name = written_path path name in
  match found with
  | None -> { unmatched with missing = name :: unmatched.missing }
  | Some found when same_binding compared wanted found -> unmatched
  | Some found ->
      let diagnostic =
        if is_own_in_parameter wanted found then
          alias_is_own_in_parameter ~asked_by name span
        else
          match wanted with
          | Known (Functor _) -> functor_not_the_same ~asked_by name span
          | Known (Plain _) | Unknown | Unusable _ ->
              module_not_the_same ~asked_by name span
      in
      { unmatched with differing = diagnostic :: unmatched.differing }

(* Whether a module type has to have everything that the other has, or be the same. *)
type strictness = At_least | Exactly

let name_difference strictness path wanted found =
  let only_in a b =
    Names.bindings a
    |> List.find_opt (fun (name, _) -> not (Names.mem name b))
    |> Option.map (fun (name, _) -> written_path path name)
  in
  match (only_in wanted found, strictness) with
  | Some name, _ -> Some (Not_in_module name)
  | None, At_least -> None
  | None, Exactly ->
      only_in found wanted |> Option.map (fun name -> Only_in_module name)

let entity_difference strictness path name (wanted : entity entry) found =
  let name = written_path path name in
  match (wanted, found) with
  | Known wanted, Known found when wanted.kind <> found.kind ->
      Some (Kind { name; wanted = wanted.kind; found = found.kind })
  | Known { kind = Type; completeness = wanted; _ }, Known { completeness; _ }
    when strictness = Exactly && wanted <> completeness ->
      Some (Abstract_in_one name)
  | (Known _ | Unknown | Unusable _), _ -> None

(* The first of the names in both that [difference] finds something for. *)
let first_difference difference wanted found =
  Names.bindings wanted
  |> List.find_map (fun (name, wanted) ->
      Names.find_opt name found |> Option.and_then (difference name wanted))

type parameter_differences =
  | Another_number of { wanted : int; found : int }
  | Compared of {
      with_parameters : compared;
          (** where the parameters of the one are those of the other *)
      differences : (string * difference) list;  (** by the parameter's name *)
    }

(* How two module types differ, by name. For [Exactly], each has to have all that
   the other has, as in OCaml. For

     module type In { int f(); }
     module type In { int f(); int more(); }

   a module with only an `f` is an `In` for the first, and not for the second. So
   neither can stand for the other.

   They can use what is declared around them, so [compared] has that too. *)
let rec module_type_difference strictness compared wanted found =
  if same_declaration wanted found then None
  else
    let pairs = pair_with ~loaded:compared.loaded wanted found in
    let compared = compared_inside compared wanted pairs in
    List.find_map (pair_difference strictness compared) pairs

(* How two functors differ that two module types declare, where [name] is the path
   to them. *)
and functor_difference strictness compared name (wanted : applicable)
    (found : applicable) =
  match parameter_differences strictness compared wanted found with
  | Another_number { wanted; found } ->
      Some (Number_of_parameters { name; wanted; found })
  | Compared { differences = (parameter, difference) :: _; _ } ->
      Some
        (difference |> inside_module_type parameter |> inside_module_type name)
  | Compared { differences = []; with_parameters } ->
      module_type_difference strictness with_parameters wanted.makes found.makes
      |> Option.map (inside_module_type name)

(* Compares the parameters of two functors. The module type of a parameter and
   that of the result can have the parameters before it in it, so those of
   [found] are taken for those of [wanted]:

     module pair(a : Any, b : Any<Key = a::Key>) : Holds<Key = b::Key>;

   For [At_least], [found] is used in the place of [wanted], so it gets the
   arguments of that. Each parameter of [wanted] then has to have what the one of
   [found] asks for, and can have more: the two change places. *)
and parameter_differences strictness compared (wanted : applicable)
    (found : applicable) =
  let difference (compared, differences) wanted found =
    match (wanted, found) with
    | Reported, _ | _, Reported -> (compared, differences)
    | Module_of wanted, Module_of found -> (
        let taken_for =
          define ~loaded:compared.loaded ~declared:found.result
            ~implementation:wanted.result
        in
        ( {
            compared with
            definitions = taken_for compared.definitions;
            matched = Lazy.map taken_for compared.matched;
          },
          match
            parameter_difference strictness compared ~wanted:wanted.base
              ~found:found.base
          with
          | None -> differences
          | Some difference ->
              (* The definition can call it something else. *)
              let named =
                match strictness with
                | At_least -> found.result
                | Exactly -> wanted.result
              in
              (parameter_name named, difference) :: differences ))
  in
  let compared =
    let within definitions =
      with_modules_around wanted.around definitions
      |> with_modules_around found.around
    in
    {
      compared with
      definitions = within compared.definitions;
      matched = Lazy.map within compared.matched;
    }
  in
  let wanted_count = Iarray.length wanted.takes
  and found_count = Iarray.length found.takes in
  if wanted_count <> found_count then
    Another_number { wanted = wanted_count; found = found_count }
  else
    let with_parameters, differences =
      Iarray.combine wanted.takes found.takes
      |> Iarray.fold_left
           (fun so_far (wanted, found) -> difference so_far wanted found)
           (compared, [])
    in
    Compared { with_parameters; differences = List.rev differences }

and parameter_difference strictness compared ~wanted ~found =
  match strictness with
  | Exactly -> module_type_difference Exactly compared wanted found
  | At_least ->
      module_type_difference At_least
        (nothing_compared ~loaded:compared.loaded (Lazy.force compared.matched))
        found wanted
      |> Option.map seen_from_the_other

and pair_difference strictness compared
    { path; declared = wanted; other = found } =
  let is_declared module_ name =
    String.Set.mem name module_.undefined_modules
  in
  (* What only has to be there can be declared or bound in the other one. *)
  let is_declared_in_found name =
    match strictness with
    | At_least when is_declared wanted name -> true
    | At_least | Exactly -> is_declared found name
  in
  let loaded = compared.loaded in
  let module_ name wanted_entry found_entry =
    let wanted_entry = entry_at ~loaded wanted_entry
    and found_entry = entry_at ~loaded found_entry in
    match
      ( is_declared wanted name,
        is_declared_in_found name,
        wanted_entry,
        found_entry )
    with
    | true, true, Known (Functor wanted), Known (Functor found) ->
        functor_difference strictness compared (written_path path name) wanted
          found
    | true, true, Known (Functor _), Known (Plain _)
    | true, true, Known (Plain _), Known (Functor _) ->
        Some (Another_module (written_path path name))
    | true, true, _, _ -> None
    | false, false, _, _ when same_binding compared wanted_entry found_entry ->
        None
    | true, false, _, _ | false, true, _, _ | false, false, _, _ ->
        Some (Another_module (written_path path name))
  in
  let module_type name wanted found =
    match (wanted, found) with
    | Known a, Known b ->
        module_type_difference Exactly compared a b
        |> Option.map (inside_module_type (written_path path name))
    | (Known _ | Unknown | Unusable _), _ -> None
  in
  [
    (fun () -> name_difference strictness path wanted.entities found.entities);
    (fun () -> name_difference strictness path wanted.modules found.modules);
    (fun () ->
      name_difference strictness path wanted.module_types found.module_types);
    (fun () ->
      first_difference
        (entity_difference strictness path)
        wanted.entities found.entities);
    (fun () -> first_difference module_ wanted.modules found.modules);
    (fun () ->
      first_difference module_type wanted.module_types found.module_types);
  ]
  |> List.find_map (fun difference -> difference ())

let asked_for_more ~loaded ~definitions ~asked ~declared =
  module_type_difference At_least
    (nothing_compared ~loaded definitions)
    asked declared

let match_module_type ~asked_by compared span ~path implementation unmatched
    name wanted =
  let found = find_module_type name implementation in
  let name = written_path path name in
  match (wanted, found) with
  | _, None -> { unmatched with missing = name :: unmatched.missing }
  | Known wanted, Some (Known found) -> (
      match module_type_difference Exactly compared wanted found with
      | None -> unmatched
      | Some difference ->
          let diagnostic =
            module_type_not_the_same ~asked_by name difference span
          in
          { unmatched with differing = diagnostic :: unmatched.differing })
  | (Known _ | Unknown | Unusable _), Some _ -> unmatched

(* What the module type declares has to be a functor in the module too if it is
   one, and a module if it is that. What is in a module is compared by itself, as
   [pair_with] pairs the two. *)
let rec match_declared ~asked_by compared span ~path implementation unmatched
    name wanted =
  let differs diagnostic =
    { unmatched with differing = diagnostic :: unmatched.differing }
  in
  let written = written_path path name in
  match (wanted, find_module ~loaded:compared.loaded name implementation) with
  | _, None -> { unmatched with missing = written :: unmatched.missing }
  | Known (Plain _), Some (Known (Functor _)) ->
      differs (functor_not_applied written span)
  | Known (Functor _), Some (Known (Plain _)) ->
      differs (module_not_functor written span)
  | Known (Functor declared), Some (Known (Functor other)) ->
      match_functor ~asked_by compared span unmatched
        { path = path @ [ name ]; declared; other }
  | (Known _ | Unknown | Unusable _), Some _ -> unmatched

(* What the functor asks of its parameters has to be declared, and it can ask for
   less. What it makes can have more than is declared. *)
and match_functor ~asked_by compared span unmatched
    ({ path; declared; other } : paired_functor) =
  let differ diagnostics =
    {
      unmatched with
      differing = List.rev_append diagnostics unmatched.differing;
    }
  in
  match parameter_differences At_least compared declared other with
  | Another_number { wanted; found } ->
      differ
        [
          wrong_number_of_parameters ~declared_in:asked_by
            (String.concat "::" path) span ~declared:wanted ~found;
        ]
  | Compared { differences = _ :: _ as differences; _ } ->
      List.map
        (fun (parameter, difference) ->
          (* Here it is the definition that asks. *)
          let difference = seen_from_the_other difference in
          parameter_asks_for_more ~declared_in:asked_by
            (written_path path parameter)
            difference span)
        differences
      |> differ
  | Compared { with_parameters; differences = [] } ->
      let pairs =
        pair_with ~loaded:compared.loaded declared.makes other.makes
        |> List.map (fun (pair : paired) ->
            { pair with path = path @ pair.path })
      in
      let compared = compared_inside with_parameters declared.makes pairs in
      match_all_names ~asked_by span compared pairs unmatched

and match_all_names ~asked_by span compared pairs unmatched =
  List.fold ~init:unmatched
    (fun unmatched pair -> match_names ~asked_by span compared pair unmatched)
    pairs

and match_names ~asked_by span compared { path; declared; other } unmatched =
  let each match_ names unmatched =
    Names.fold
      (fun name entry unmatched -> match_ span ~path other unmatched name entry)
      names unmatched
  in
  let at_entry match_ span ~path other unmatched name entry =
    entry_at ~loaded:compared.loaded entry
    |> match_ ~asked_by compared span ~path other unmatched name
  in
  let by_type, by_binding =
    Names.partition
      (fun name _ -> String.Set.mem name declared.undefined_modules)
      declared.modules
  in
  unmatched
  |> each (match_entity ~asked_by) declared.entities
  |> each (at_entry match_declared) by_type
  |> each (at_entry match_binding) by_binding
  |> each (match_module_type ~asked_by compared) declared.module_types

let mismatches ~loaded ~asked_by ~at ~definitions ~module_type ~implementation =
  let pairs = pair_with ~loaded module_type implementation in
  let compared =
    compared_inside (nothing_compared ~loaded definitions) module_type pairs
  in
  let { missing; differing } =
    match_all_names ~asked_by at compared pairs { missing = []; differing = [] }
  in
  match List.rev missing with
  | [] -> differing
  | missing -> not_all_declared ~asked_by missing at :: differing

let depends_on_awaited ~loaded ~at ~definitions ~module_type ~implementation =
  let definitions = { definitions with awaited = nothing_awaited } in
  mismatches ~loaded ~asked_by:Given_module_type ~at ~definitions ~module_type
    ~implementation
  |> List.is_empty |> not
