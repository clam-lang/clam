module Body_id = Symbol.Body_id

(* The ids that [go_through] comes to. It gets a mapper that replaces nothing. *)
let ids go_through =
  let found = ref Body_id.Set.empty in
  let body id =
    found := Body_id.Set.add id !found;
    id
  in
  go_through
    {
      Core_map.abstract = (fun symbol -> Abstract symbol);
      body;
      global = Fun.id;
    };
  !found

let in_adt adt = ids (fun mapper -> ignore (Core_map.adt mapper adt))

let named ({ imports; variables; functions; _ } : Core.t) =
  ids (fun mapper ->
      List.iter (fun import -> ignore (Core_map.import mapper import)) imports;
      List.iter (fun v -> ignore (Core_map.variable mapper v)) variables;
      List.iter (fun f -> ignore (Core_map.fn mapper f)) functions)

let reached_from ids ~find =
  let rec add id adts =
    if Body_id.Map.mem id adts then adts
    else
      match find id with
      | None -> adts
      | Some adt ->
          Body_id.Map.add id adt adts |> Body_id.Set.fold add (in_adt adt)
  in
  Body_id.Set.fold add ids Body_id.Map.empty

let in_core ~find core = reached_from (named core) ~find

let in_types ~find types =
  reached_from ~find
    (ids (fun mapper ->
         List.iter (fun ty -> ignore (Core_map.ty mapper ty)) types))
