module Body_id = Symbol.Body_id

type containing = { real : Symbol.t; declared : Ty.slot }
type t = { symbols : Symbol.t Symbol.Map.t; bodies : containing Body_id.Map.t }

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
  {
    symbols =
      List.map (fun { symbol; real; _ } -> (symbol, real)) pairs
      |> Symbol.Map.of_list;
    bodies = List.fold ~init:Body_id.Map.empty (add_bodies types) pairs;
  }

let symbol t declared = Symbol.Map.find_opt declared t.symbols

let body t ~type_of id =
  match Body_id.Map.find_opt id t.bodies with
  | None -> id
  | Some { real; declared } ->
      paired_bodies declared (type_of real)
      |> List.find_opt (fun (declared, _) -> Body_id.equal declared id)
      |> Option.fold ~none:id ~some:(fun (_, real) -> real)
