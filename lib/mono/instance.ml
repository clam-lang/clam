open Core
module Body_id = Symbol.Body_id

(* The structs that the body has of its own, by what they are in the
   application. `Interface` does not know of those in functions.

   One that is really another struct of the body is left out, and {!make} asks
   for that one: with `module store : Store { ... }` in the body, the struct that
   `Store` has written out is a struct inside `store` and one outside. The two
   have different numbers in the body, and every C file has to use the same. *)
let own_adts (mapper : Core_map.mapper) adts =
  let is_itself id ~real =
    match Body_id.unapply real with
    | Some (_, written) -> Body_id.equal id written
    | None -> false
  in
  let add id adt own =
    match Body_id.owner id with
    | Functor _ ->
        let real = mapper.body id in
        if is_itself id ~real then
          Body_id.Map.add real { (Core_map.adt mapper adt) with id = real } own
        else own
    | In_file _ | Module _ | Module_type | Parameter _ | Application _ -> own
  in
  Body_id.Map.fold add adts Body_id.Map.empty

let defined_in ({ variables; functions; _ } : Core.t) =
  List.map (fun ({ symbol; _ } : variable) -> symbol) variables
  @ List.map (fun ({ symbol; _ } : fn) -> symbol) functions
  |> Symbol.Set.of_list

type abstract_type = { ty : ty; adts : adt Body_id.Map.t }
type t = { code : Core.t; abstract_types : abstract_type list }

let abstract_type lookup application_id symbol =
  let ({ abstract; _ } : Core_map.mapper) =
    Lookup.mapper_of_application lookup application_id
      ~global:(Lookup.global lookup)
  in
  let { ty; _ } : slot = abstract symbol in
  let ({ adts; declared = _ } : Aggregates.needed) =
    Aggregates.needed_in_types (Lookup.structs lookup) [ ty ]
  in
  { ty; adts }

let known_abstract_types lookup
    ({ application_id; abstract_types; _ } : Realized.application) =
  let lookup = Lookup.of_what_was_read lookup in
  abstract_types
  |> List.filter_map (fun symbol ->
      match abstract_type lookup application_id symbol with
      | ty -> Some ty
      | exception Lookup.Failed _ -> None)

let make lookup module_ (body : Core.t) =
  let application_id = Lookup.application_id module_ in
  let definition = Lookup.name module_ in
  let defined = defined_in body in
  let global symbol : Lookup.global =
    if Symbol.Set.mem symbol defined then
      { global = Native (definition symbol); header = None }
    else Lookup.global_in_module lookup module_ symbol
  in
  let mapper = Lookup.mapper_of_application lookup application_id ~global in
  let adts = own_adts mapper body.adts in
  let own id = Body_id.Map.find_opt id adts in
  let structs = Lookup.structs lookup ~own in
  {
    code = Real_core.make { mapper; global; structs; definition } body;
    abstract_types =
      Lookup.abstract_types module_
      |> List.map (abstract_type lookup application_id);
  }
