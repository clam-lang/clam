type checked = { interface : Interface.t; typed : Typed.t }

let printed (result, diagnostics) =
  diagnostics
  |> List.iter (fun d -> print_endline (Source.Diagnostic.to_string d));
  result

let parse src =
  let lexed = Lexer.run src in
  let tree, diagnostics = Parser.parse_file lexed.tokens in
  let tree = printed (tree, lexed.diagnostics @ diagnostics) in
  Option.get (Ast.file (Cst.Node.root tree))

let check src =
  let loaded = Modules.Loaded.empty in
  let file = parse src in
  let names =
    Modules.of_implementation
      (Symbol.Module_id.of_file ~project_root:(Path.of_string "/")
         (Path.of_string "/main"))
      ~interface:None ~loaded
      ~include_:(fun _ -> Not_found)
      file
    |> fun { module_; diagnostics; _ } -> printed (module_, diagnostics)
  in
  let calls : Check.calls =
    Run { steps = Core_eval.default_steps; depth = Core_eval.default_depth }
  in
  let source : Check.source =
    { path = Path.of_string "/main.clm"; text = src }
  in
  let of_modules _ = failwith "the source includes nothing" in
  let resolved = Resolve.run ~loaded names file |> printed in
  let { Interface.own = interface; _ }, constexpr =
    Interface.read Target.host ~loaded names Implementation ~interface:None
      ~included:(Interface.prelude Target.host)
      ~checks:
        (Check.constexpr Target.host ~loaded names ~resolved ~calls ~of_modules
           source file)
      file
    |> printed
  in
  let typed =
    Check.run Target.host ~loaded names ~resolved ~interface ~real:None
      ~constexpr ~of_modules source file
    |> fun { Check.typed; diagnostics; constants = _; unknown_members = _ } ->
    printed (typed, diagnostics)
  in
  { interface; typed }

let symbols ({ module_id; next_index; _ } : Typed.t) =
  Symbol.Supply.create module_id ~next_index
