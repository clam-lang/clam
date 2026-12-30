open Module_contents

let unknown_beside declared names =
  Names.union
    (fun _ entry _ -> Some entry)
    declared
    (Names.map (fun _ -> Unknown) names)

let rec with_any_name declared =
  let inside = function
    | Known (Plain inside) -> Known (Plain (with_any_name inside))
    | (Known (Functor _) | Unknown | Not_implemented _) as entry -> entry
  in
  {
    declared with
    modules = Names.map inside declared.modules;
    other_names = Not_known;
  }

let rec add_from implementation declared =
  let add_inside name = function
    | Known (Plain inside) as entry -> (
        match find_module name implementation with
        | Some (Known (Plain other)) -> Known (Plain (add_from other inside))
        | Some (Unknown | Not_implemented _) ->
            Known (Plain (with_any_name inside))
        | Some (Known (Functor _)) | None -> entry)
    | (Known (Functor _) | Unknown | Not_implemented _) as entry -> entry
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
