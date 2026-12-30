open Core
module Body_id = Symbol.Body_id

(* The name in the application of a function or a variable that the body makes.
   One that the functor does not show, or that has no name in the source, is known
   by its name in the body and the module that is made. *)
let name_in_application lookup instance_id (application : Realized.application)
    =
  let shown = Lookup.shown lookup application in
  fun symbol ->
    match Symbol.Map.find_opt symbol shown with
    | Some made -> made
    | None ->
        let owner : Symbol.Owner.t =
          match Symbol.owner symbol with
          | File -> application.owner
          | (Module _ | Module_type | Parameter _ | Functor _ | Application _)
            as owner ->
              Symbol.Owner.in_application owner ~made:application.owner
        in
        Symbol.instantiate symbol instance_id ~owner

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

let defined_in ({ variables; functions; _ } : Core.t) =
  List.map (fun ({ symbol; _ } : variable) -> symbol) variables
  @ List.map (fun ({ symbol; _ } : fn) -> symbol) functions
  |> Symbol.Set.of_list

type abstract_type = { ty : ty; adts : adt Body_id.Map.t }
type t = { code : Core.t; abstract_types : abstract_type list }

let abstract_type lookup ({ application_id; _ } : Realized.application) symbol =
  let ({ abstract; _ } : Core_map.mapper) =
    Lookup.mapper_of_application lookup application_id
      ~global:(Lookup.global lookup)
  in
  let ty = abstract symbol in
  { ty; adts = Used_adts.in_types ~find:(Lookup.adt lookup) [ ty ] }

let known_abstract_types lookup (application : Realized.application) =
  let lookup = Lookup.of_what_was_read lookup in
  application.abstract_types
  |> List.filter_map (fun symbol ->
      match abstract_type lookup application symbol with
      | ty -> Some ty
      | exception Lookup.Failed _ -> None)

let make lookup instance_id (application : Realized.application) (body : Core.t)
    =
  let definition = name_in_application lookup instance_id application in
  let own symbol : Lookup.global =
    { global = Native (definition symbol); header = None }
  in
  let defined = defined_in body in
  let global symbol =
    if Symbol.Set.mem symbol defined then own symbol
    else
      match Lookup.global_in_application lookup application symbol with
      | Is global -> global
      | Made_there symbol -> own symbol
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
  {
    code = Real_core.make { mapper; global; adt; definition } body;
    abstract_types =
      List.map (abstract_type lookup application) application.abstract_types;
  }

let inside lookup instance_id (application : Realized.application) =
  let name = name_in_application lookup instance_id application in
  Lookup.applications_in_body lookup application.application_id.functor_
  |> List.map (fun (in_body, inner) ->
      ( Symbol.Instance_id.in_application ~made:instance_id in_body,
        Lookup.inside_application lookup ~name application inner ))
