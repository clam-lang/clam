type names = {
  counterparts : Symbol.t Symbol.Map.t;
  paths : string list Symbol.Map.t;
}

type t = {
  pairs : Modules.paired list;
  names : names Lazy.t;
  around : t option;
}

(* An alias in the base gives the same symbols again. The first one counts. *)
let add_first symbol found names =
  if Symbol.Map.mem symbol names then names
  else Symbol.Map.add symbol found names

let add_names names ({ path; declared; other } : Modules.paired) =
  let add_counterpart counterparts ({ symbol; _ } : Modules.entity) =
    Modules.symbol_in other symbol
    |> Option.fold ~none:counterparts ~some:(fun instantiated ->
        add_first symbol instantiated counterparts)
  in
  let add_path paths ({ symbol; _ } : Modules.entity) =
    add_first symbol path paths
  in
  {
    counterparts =
      Modules.entities declared
      |> List.fold ~init:names.counterparts add_counterpart;
    paths = Modules.entities other |> List.fold ~init:names.paths add_path;
  }

let create ?around pairs =
  let none = { counterparts = Symbol.Map.empty; paths = Symbol.Map.empty } in
  { pairs; names = lazy (List.fold ~init:none add_names pairs); around }

let pairs { pairs; _ } = pairs

let rec counterpart { names; around; _ } symbol =
  match
    (Symbol.Map.find_opt symbol (Lazy.force names).counterparts, around)
  with
  | (Some _ as found), _ -> found
  | None, Some around -> counterpart around symbol
  | None, None -> None

let path { names; _ } symbol =
  Symbol.Map.find_opt symbol (Lazy.force names).paths

let rec with_body { pairs; around; _ } id =
  let has_it ({ declared; _ } : Modules.paired) =
    Modules.has_body declared id
  in
  match (List.find_opt has_it pairs, around) with
  | (Some _ as found), _ -> found
  | None, Some around -> with_body around id
  | None, None -> None
