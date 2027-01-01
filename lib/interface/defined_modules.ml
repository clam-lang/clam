module Body_id = Symbol.Body_id

type t = {
  counterparts : Counterparts.t;
  types : Ty.slot Symbol.Map.t;
  arguments : Symbol.Application.argument Symbol.Instance_id.Map.t;
  applications : Symbol.Application.mapped;
      (** what [application] has found. Each use of a type asks. *)
}

let create modules ~types =
  let as_argument ({ declared; other; _ } : Modules.paired) =
    Modules.instance_id declared
    |> Option.map (fun instance -> (instance, Modules.as_argument other))
  in
  {
    counterparts = Counterparts.create modules ~types;
    types;
    applications = Symbol.Application.nothing_mapped ();
    arguments =
      List.filter_map as_argument modules
      |> List.to_seq |> Symbol.Instance_id.Map.of_seq;
  }

let symbol t = Counterparts.symbol t.counterparts

let declared_type t declared =
  symbol t declared
  |> Option.and_then (fun _ -> Symbol.Map.find_opt declared t.types)

let arguments t = t.arguments

let rec argument t (written : Symbol.Application.argument) =
  match written.identity with
  | File _ | C_headers _ | Parameter _ -> written
  | Made_by _ ->
      Symbol.Application.map_argument ~functor_:(Fun.const None) (argument t)
        written
  | Module { written_in = Body_of _ | Application _; _ } -> written
  | Module { instance; written_in = File_top } ->
      Symbol.Instance_id.Map.find_opt instance t.arguments
      |> Option.fold ~none:written ~some:(argument t)

let application t =
  Symbol.Application.map_arguments ~mapped:t.applications
    ~functor_:(Fun.const None) (argument t)

let applied_symbol t symbol =
  Symbol.application symbol
  |> Option.fold ~none:symbol ~some:(fun written ->
      Symbol.apply symbol (application t written))

let applied_body t id =
  Body_id.application id
  |> Option.fold ~none:id ~some:(fun written ->
      Body_id.apply id (application t written))

let body t ~type_of id =
  Counterparts.body ~type_of t.counterparts id
  |> Option.value ~default:id |> applied_body t
