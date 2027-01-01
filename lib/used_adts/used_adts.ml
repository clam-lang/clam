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
let in_body body = ids (fun mapper -> ignore (Core_map.body mapper body))

let named ({ imports; variables; functions; _ } : Core.t) =
  ids (fun mapper ->
      List.iter (fun import -> ignore (Core_map.import mapper import)) imports;
      List.iter (fun v -> ignore (Core_map.variable mapper v)) variables;
      List.iter (fun f -> ignore (Core_map.fn mapper f)) functions)

(* What [find] gives for [ids], and for the ids that [inside] finds in what it
   gives, and so on. *)
let reached_from ids ~find ~inside =
  let rec add id found =
    if Body_id.Map.mem id found then found
    else
      match find id with
      | None -> found
      | Some definition ->
          Body_id.Map.add id definition found
          |> Body_id.Set.fold add (inside definition)
  in
  Body_id.Set.fold add ids Body_id.Map.empty

let in_core ~find core = reached_from (named core) ~find ~inside:in_adt
let bodies_in_core ~find core = reached_from (named core) ~find ~inside:in_body

let in_types ~find types =
  reached_from ~find ~inside:in_adt
    (ids (fun mapper ->
         List.iter (fun ty -> ignore (Core_map.ty mapper ty)) types))
