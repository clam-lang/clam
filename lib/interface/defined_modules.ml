module Body_id = Symbol.Body_id

type t = {
  counterparts : Counterparts.t;
  arguments : Symbol.Application.argument Symbol.Instance_id.Map.t;
}

let create modules ~types =
  let as_argument ({ declared; other; _ } : Modules.paired) =
    Modules.instance_id declared
    |> Option.map (fun instance -> (instance, Modules.as_argument other))
  in
  {
    counterparts = Counterparts.create modules ~types;
    arguments =
      List.filter_map as_argument modules
      |> List.to_seq |> Symbol.Instance_id.Map.of_seq;
  }

let symbol t = Counterparts.symbol t.counterparts
let arguments t = t.arguments

let rec argument t (written : Symbol.Application.argument) =
  match written.identity with
  | File _ | C_headers _ | Parameter _ -> written
  | Module instance ->
      Symbol.Instance_id.Map.find_opt instance t.arguments
      |> Option.fold ~none:written ~some:(argument t)

let application t ({ functor_; arguments } : Symbol.Application.t) :
    Symbol.Application.t =
  { functor_; arguments = List.map (argument t) arguments }

let applied_symbol t symbol =
  Symbol.application symbol
  |> Option.fold ~none:symbol ~some:(fun written ->
      Symbol.apply symbol (application t written))

let applied_body t id =
  Body_id.application id
  |> Option.fold ~none:id ~some:(fun written ->
      Body_id.apply id (application t written))

let body t ~type_of id =
  Counterparts.body t.counterparts ~type_of id
  |> Option.value ~default:id |> applied_body t
