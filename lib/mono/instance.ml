open Core
module Body_id = Symbol.Body_id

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

let make lookup
    ({ application; name = definition; _ } as module_ : Lookup.made_module)
    (body : Core.t) =
  let defined = defined_in body in
  let global symbol : Lookup.global =
    if Symbol.Set.mem symbol defined then
      { global = Native (definition symbol); header = None }
    else Lookup.global_in_module lookup module_ symbol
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
