module Body_id = Symbol.Body_id

type containing = { real : Symbol.t; declared : Ty.slot }

type t = {
  symbols : Symbol.t Symbol.Map.t;
  bodies : containing Body_id.Map.t;
  arguments : Symbol.Application.argument Symbol.Instance_id.Map.t;
}

(* The structs and enums that are in the same place of two types. The members are
   not a part of a type. *)
let paired_bodies a b =
  let pairs = ref [] in
  let same_body a b =
    pairs := (a, b) :: !pairs;
    true
  in
  ignore (Ty.slots_agree_with ~same_body a b);
  !pairs

type pair = { module_ : Modules.t; symbol : Symbol.t; real : Symbol.t }

let pairs_of ({ declared; other; _ } : Modules.paired) =
  Modules.entities declared
  |> List.filter_map (fun ({ symbol; _ } : Modules.entity) ->
      Modules.symbol_in other symbol
      |> Option.map (fun real -> { module_ = declared; symbol; real }))

(* The type of a declared module can also have structs of others in it, as after
   `module s : Shape<Point = shape::Point>;`. They are what they are already. *)
let add_bodies types bodies { module_; symbol; real } =
  match Symbol.Map.find_opt symbol types with
  | None -> bodies
  | Some declared ->
      paired_bodies declared declared
      |> List.filter (fun (body, _) -> Modules.has_body module_ body)
      |> List.fold ~init:bodies (fun bodies (body, _) ->
          Body_id.Map.add body { real; declared } bodies)

let create modules ~types =
  let pairs = List.concat_map pairs_of modules in
  let as_argument ({ declared; other; _ } : Modules.paired) =
    Modules.instance_id declared
    |> Option.map (fun instance -> (instance, Modules.as_argument other))
  in
  {
    symbols =
      List.map (fun { symbol; real; _ } -> (symbol, real)) pairs
      |> Symbol.Map.of_list;
    bodies = List.fold ~init:Body_id.Map.empty (add_bodies types) pairs;
    arguments =
      List.filter_map as_argument modules
      |> List.to_seq |> Symbol.Instance_id.Map.of_seq;
  }

let symbol t declared = Symbol.Map.find_opt declared t.symbols
let arguments t = t.arguments

let rec argument t (written : Symbol.Application.argument) =
  match written.identity with
  | File _ | C_headers _ -> written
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
  match Body_id.Map.find_opt id t.bodies with
  | None -> applied_body t id
  | Some { real; declared } ->
      paired_bodies declared (type_of real)
      |> List.find_opt (fun (declared, _) -> Body_id.equal declared id)
      |> Option.fold ~none:id ~some:(fun (_, real) -> applied_body t real)
