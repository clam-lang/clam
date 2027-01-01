type t = {
  path : Path.t;
  lines : Source.Lines.t Lazy.t;
  functions : Core_eval.function_ Lazy.t Symbol.Map.t;
}

let create ~path ~text ~symbols ({ values; structs; _ } : Interface.t) functions
    =
  let lines = lazy (Source.Lines.of_text text) in
  let is_assignable =
    Value_facts.is_assignable (fun id -> Symbol.Body_id.Map.find_opt id structs)
  in
  let lowered fn : Core_eval.function_ =
    let { Lower.fn; declared_const } =
      Lower.function_alone ~symbols
        ~value:(fun symbol -> Symbol.Map.find_opt symbol values)
        ~structs ~is_assignable ~file:path ~lines:(Lazy.force lines) fn
    in
    { fn; declared_const }
  in
  {
    path;
    lines;
    functions = Symbol.Map.map (fun fn -> lazy (lowered fn)) functions;
  }

let find { functions; _ } symbol =
  match Symbol.Map.find_opt symbol functions with
  | Some function_ -> Lazy.force function_
  | None ->
      failwith "a `constexpr` function of another module that cannot be run"

let extension { path; _ } =
  match Path.extension path with
  | Some extension -> extension
  | None -> failwith "a file of Clam without an extension"

let position { lines; _ } ({ start; _ } : Source.Span.t) =
  Source.Lines.position (Lazy.force lines) start
