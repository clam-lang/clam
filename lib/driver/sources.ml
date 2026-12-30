module Positions = Map.Make (Int)

type source = {
  path : Path.t;
  text : string;
  diagnostics : Source.Diagnostic.t list;
}

type t = {
  by_position : source Positions.t;
  position_of : int Path.Map.t;
  next : int;
}

let empty =
  { by_position = Positions.empty; position_of = Path.Map.empty; next = 0 }

let record source { by_position; position_of; next } =
  let others =
    Path.Map.find_opt source.path position_of
    |> Option.fold ~none:by_position ~some:(fun earlier ->
        Positions.remove earlier by_position)
  in
  {
    by_position = Positions.add next source others;
    position_of = Path.Map.add source.path next position_of;
    next = next + 1;
  }

let add_diagnostics path diagnostics t =
  let add source =
    {
      source with
      diagnostics =
        Source.Diagnostic.sort_by_position (diagnostics @ source.diagnostics);
    }
  in
  match Path.Map.find_opt path t.position_of with
  | None -> t
  | Some position ->
      {
        t with
        by_position = Positions.update position (Option.map add) t.by_position;
      }

let find path t =
  Path.Map.find_opt path t.position_of
  |> Option.and_then (fun position -> Positions.find_opt position t.by_position)

let in_order t =
  Positions.to_seq t.by_position
  |> Seq.map (fun (_, source) -> source)
  |> List.of_seq

let have_errors t =
  Positions.exists
    (fun _ { diagnostics; _ } ->
      List.exists Source.Diagnostic.is_error diagnostics)
    t.by_position
