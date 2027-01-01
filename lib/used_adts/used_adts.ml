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
      Core_map.abstract =
        (fun symbol -> Core_type.unqualified (Abstract symbol));
      body;
      global = Fun.id;
      constant = Fun.id;
    };
  !found

let in_body body = ids (fun mapper -> ignore (Core_map.body mapper body))

let named ({ imports; variables; functions; _ } : Core.t) =
  ids (fun mapper ->
      List.iter (fun import -> ignore (Core_map.import mapper import)) imports;
      List.iter (fun v -> ignore (Core_map.variable mapper v)) variables;
      List.iter (fun f -> ignore (Core_map.fn mapper f)) functions)

let bodies_in_core ~find core =
  let rec add id found =
    if Body_id.Map.mem id found then found
    else
      match find id with
      | None -> found
      | Some body ->
          Body_id.Map.add id body found |> Body_id.Set.fold add (in_body body)
  in
  Body_id.Set.fold add (named core) Body_id.Map.empty
