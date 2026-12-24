type checked = { values : Interface.t; typed : Typed.t }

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
      (Symbol.Module_id.of_path "main")
      ~interface:None
      ~include_:(fun _ -> Not_found)
      file
    |> printed
  in
  let values = Interface.read names ~declared:Interface.empty file |> printed in
  let resolved = Resolve.run names file |> printed in
  let typed = Check.run names ~resolved ~values file |> printed in
  { values; typed }
