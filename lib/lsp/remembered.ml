let find_or_add table key compute =
  match Hashtbl.find_opt table key with
  | Some value -> value
  | None ->
      let value = compute () in
      Hashtbl.replace table key value;
      value
