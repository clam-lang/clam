open Module_contents

let unknown_beside declared names =
  Names.union
    (fun _ entry _ -> Some entry)
    declared
    (Names.map (fun _ -> Unknown) names)

let rec with_any_name ~loaded declared =
  let inside entry =
    match entry_at ~loaded entry with
    | Known (Plain inside) ->
        Known (Here (Plain (with_any_name ~loaded inside)))
    | Known (Functor _) | Unknown | Unusable _ -> entry
  in
  {
    declared with
    modules = Names.map inside declared.modules;
    other_names = Not_known;
  }

let rec add_from ~loaded implementation declared =
  let add_inside name entry =
    match entry_at ~loaded entry with
    | Known (Plain inside) -> (
        match find_module ~loaded name implementation with
        | Some (Known (Plain other)) ->
            Known (Here (Plain (add_from ~loaded other inside)))
        | Some (Unknown | Unusable _) ->
            Known (Here (Plain (with_any_name ~loaded inside)))
        | Some (Known (Functor _)) | None -> entry)
    | Known (Functor _) | Unknown | Unusable _ -> entry
  in
  {
    declared with
    entities = unknown_beside declared.entities implementation.entities;
    module_types =
      unknown_beside declared.module_types implementation.module_types;
    modules =
      unknown_beside
        (Names.mapi add_inside declared.modules)
        implementation.modules;
    other_names = implementation.other_names;
  }
