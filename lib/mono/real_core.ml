open Core

type names = {
  mapper : Core_map.mapper;
  global : Symbol.t -> Lookup.global;
  structs : Aggregates.definitions;
  definition : Symbol.t -> Symbol.t;
}

(* A C symbol is here once for each type that it is declared with. More than one
   is an error, which the driver reports. *)
let once imports =
  let add ((symbols, c), imports) import =
    match Core_type.imported import with
    | Native symbol when Symbol.Set.mem symbol symbols -> ((symbols, c), imports)
    | Native symbol -> ((Symbol.Set.add symbol symbols, c), import :: imports)
    | C_symbol name ->
        let others = String.Map.find_opt name c |> Option.value ~default:[] in
        if List.exists (Core_type.equal_imports import) others then
          ((symbols, c), imports)
        else
          ( (symbols, String.Map.add name (import :: others) c),
            import :: imports )
    | Header_function _ | Header_variable _ | Header_macro _ ->
        ((symbols, c), imports)
  in
  let _, imports =
    List.fold ~init:((Symbol.Set.empty, String.Map.empty), []) add imports
  in
  List.rev imports

let header { global; _ } import =
  match Core_type.imported import with
  | Native symbol ->
      let ({ header; global = _ } : Lookup.global) = global symbol in
      header
  | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ -> None

let make ({ mapper; structs; definition; global = _ } as names) (core : Core.t)
    =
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
  let ({ adts; declared } : Aggregates.needed) =
    Aggregates.needed_in_core structs real
  in
  { real with adts; declared }
