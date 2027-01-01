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
  let file = parse src in
  let names =
    Modules.of_implementation
      (Symbol.Module_id.of_file ~project_root:(Path.of_string "/")
         (Path.of_string "/main"))
      ~interface:None
      ~include_:(fun _ -> Not_found)
      file
    |> fun { module_; diagnostics; _ } -> printed (module_, diagnostics)
  in
  let { Interface.own = interface; _ } =
    Interface.read Target.host names Implementation ~interface:None
      ~included:(Interface.prelude Target.host)
      ~constant:(Check.constant Target.host)
      ~eval_const:(Check.eval_const Target.host)
      file
    |> printed
  in
  let resolved = Resolve.run names file |> printed in
  let typed =
    Check.run Target.host names ~resolved ~interface
      ~calls:
        (Run
           {
             steps = Core_eval.default_steps;
             depth = Core_eval.default_depth;
             file = Path.of_string "/main.clm";
             text = src;
           })
      file
    |> printed
  in
  { interface; typed }

let symbols ({ module_id; next_index; _ } : Typed.t) =
  Symbol.Supply.create module_id ~next_index
