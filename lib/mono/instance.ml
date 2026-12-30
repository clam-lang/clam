open Core
module Body_id = Symbol.Body_id

(* The name in the application of each function and variable that the body
   defines. One that the functor does not show, or that has no name in the
   source, gets a new one. *)
let definitions lookup ({ made; owner; _ } : Realized.application) symbols
    { variables; functions; _ } =
  let add_shown declared made definitions =
    match Lookup.global_in_functor lookup declared with
    | Defined_there symbol -> Symbol.Map.add symbol made definitions
    | Of_parameter _ | Outside _ -> definitions
  in
  let add_defined definitions symbol =
    if Symbol.Map.mem symbol definitions then definitions
    else
      let own = Symbol.Supply.make symbols ~owner (Symbol.name symbol) in
      Symbol.Map.add symbol own definitions
  in
  List.map (fun ({ symbol; _ } : variable) -> symbol) variables
  @ List.map (fun ({ symbol; _ } : fn) -> symbol) functions
  |> List.fold
       ~init:(Symbol.Map.fold add_shown made Symbol.Map.empty)
       add_defined

(* The structs that the body has of its own, by what they are in the
   application. `Interface` does not know of those in functions. *)
let own_adts (mapper : Core_map.mapper) adts =
  let add id adt own =
    match Body_id.owner id with
    | Functor _ ->
        let id = mapper.body id in
        Body_id.Map.add id { (Core_map.adt mapper adt) with id } own
    | File | Module _ | Module_type | Parameter _ | Application _ -> own
  in
  Body_id.Map.fold add adts Body_id.Map.empty

let make lookup (application : Realized.application) ~symbols body =
  let definitions = definitions lookup application symbols body in
  let definition symbol = Symbol.Map.find symbol definitions in
  let own symbol : Lookup.global =
    { global = Native (definition symbol); header = None }
  in
  let global symbol =
    if Symbol.Map.mem symbol definitions then own symbol
    else
      match Lookup.global_in_application lookup application symbol with
      | Some global -> global
      | None -> failwith "a function that the body of the functor has not"
  in
  let mapper =
    Lookup.mapper_of_application lookup application.application_id ~global
  in
  let adts = own_adts mapper body.adts in
  let adt id =
    match Body_id.Map.find_opt id adts with
    | Some _ as adt -> adt
    | None -> Lookup.adt lookup id
  in
  Real_core.make { mapper; global; adt; definition } body
