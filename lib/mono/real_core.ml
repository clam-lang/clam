open Core

type names = {
  mapper : Core_map.mapper;
  global : Symbol.t -> Lookup.global;
  adt : Symbol.Body_id.t -> adt option;
  definition : Symbol.t -> Symbol.t;
}

let once imports =
  let add (declared, imports) import =
    match Core_type.imported import with
    | Native symbol when Symbol.Set.mem symbol declared -> (declared, imports)
    | Native symbol -> (Symbol.Set.add symbol declared, import :: imports)
    | C_symbol _ -> (declared, import :: imports)
    | Header_function _ | Header_variable _ | Header_macro _ ->
        (declared, imports)
  in
  let _, imports = List.fold ~init:(Symbol.Set.empty, []) add imports in
  List.rev imports

let header { global; _ } import =
  match Core_type.imported import with
  | Native symbol ->
      let ({ header; global = _ } : Lookup.global) = global symbol in
      header
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ -> None

let make ({ mapper; adt; definition; global = _ } as names) (core : Core.t) =
  let variable (v : variable) =
    { (Core_map.variable mapper v) with symbol = definition v.symbol }
  in
  let fn (f : fn) =
    { (Core_map.fn mapper f) with symbol = definition f.symbol }
  in
  let real =
    {
      core with
      imports = List.map (Core_map.import mapper) core.imports |> once;
      headers = core.headers @ List.filter_map (header names) core.imports;
      variables = List.map variable core.variables;
      functions = List.map fn core.functions;
    }
  in
  { real with adts = Used_adts.in_core ~find:adt real }
