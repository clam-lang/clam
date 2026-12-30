open Interface_intf.Types
module Body_id = Symbol.Body_id

(* Each function, variable and type that the body declares, with the one of the
   application. *)
let paired_entities ({ declared; other; _ } : Modules.paired) =
  Modules.entities declared
  |> List.filter_map (fun ({ symbol; kind; _ } : Modules.entity) ->
      Modules.symbol_in other symbol
      |> Option.map (fun applied -> (kind, symbol, applied)))

let paired_values pair =
  paired_entities pair
  |> List.filter_map (fun ((kind : Modules.entity_kind), symbol, applied) ->
      match kind with
      | Function | Variable -> Some (symbol, applied)
      | Type | Constant -> None)

let paired_types pair =
  paired_entities pair
  |> List.filter_map (fun ((kind : Modules.entity_kind), symbol, applied) ->
      match kind with
      | Type -> Some (symbol, applied)
      | Function | Variable | Constant -> None)

let becomes ~abstract ~arguments ({ pairs; _ } : Modules.application) =
  let add_type type_of (symbol, applied) =
    if abstract symbol then
      Symbol.Map.add symbol (Ty.mutable_ (Abstract applied)) type_of
    else type_of
  in
  let add_value symbol_of (symbol, applied) =
    Symbol.Map.add symbol applied symbol_of
  in
  {
    arguments with
    type_of =
      List.concat_map paired_types pairs
      |> List.fold ~init:arguments.type_of add_type;
    symbol_of =
      List.concat_map paired_values pairs
      |> List.fold ~init:arguments.symbol_of add_value;
  }

module Functors = Map.Make (struct
  type t = Symbol.Module_id.t * string

  let compare (a, name) (b, other) =
    match Symbol.Module_id.compare a b with
    | 0 -> String.compare name other
    | order -> order
end)

type in_functors = {
  names : realized;
  bodies : (Body_id.t * Body_id.t) list Functors.t;
}

let in_functors names =
  let add id real bodies =
    match Body_id.owner id with
    | Functor { name; _ } ->
        Functors.update
          (Body_id.module_id id, name)
          (fun found -> Some ((id, real) :: Option.value ~default:[] found))
          bodies
    | File | Module _ | Module_type | Parameter _ | Application _ -> bodies
  in
  { names; bodies = Body_id.Map.fold add names.body_of Functors.empty }

(* What a name of the body is in the application, where the way of a name of the
   application goes on. *)
let in_application becomes application : Ty.substitution =
  let abstract symbol =
    Symbol.Map.find_opt symbol becomes.type_of
    |> Option.value ~default:(Ty.mutable_ (Abstract symbol))
  in
  let body id =
    match Body_id.owner id with
    | Functor _ -> Body_id.apply id application
    | File | Module _ | Module_type | Parameter _ | Application _ ->
        Body_id.Map.find_opt id becomes.body_of |> Option.value ~default:id
  in
  { abstract; body }

let realized { names; bodies } ~becomes
    ({ pairs; application_id; _ } : Modules.application) =
  let ({ body; _ } as substitution : Ty.substitution) =
    in_application becomes application_id
  in
  let own, inside =
    List.partition (fun ({ path; _ } : Modules.paired) -> path = []) pairs
  in
  let real_symbol symbol =
    Symbol.Map.find_opt symbol becomes.symbol_of |> Option.value ~default:symbol
  in
  let real_type (symbol, applied) =
    Symbol.Map.find_opt symbol names.type_of
    |> Option.map (fun slot -> (applied, Ty.substitute substitution slot))
  in
  let real_value (symbol, applied) =
    Symbol.Map.find_opt symbol names.symbol_of
    |> Option.map (fun real -> (applied, real_symbol real))
  in
  let ({ functor_; _ } : Symbol.Application.t) = application_id in
  {
    type_of =
      List.concat_map paired_types inside
      |> List.filter_map real_type |> Symbol.Map.of_list;
    symbol_of =
      List.concat_map paired_values inside
      |> List.filter_map real_value |> Symbol.Map.of_list;
    body_of =
      Functors.find_opt (functor_.module_id, functor_.name) bodies
      |> Option.value ~default:[]
      |> List.map (fun (id, real) ->
          (Body_id.apply id application_id, body real))
      |> Body_id.Map.of_list;
    made =
      List.concat_map paired_values own
      |> List.map (fun (_, applied) -> applied)
      |> Symbol.Set.of_list;
    argument_of = Symbol.Instance_id.Map.empty;
  }
