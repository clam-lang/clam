module C = Cst

let rec tokens_of (tree : C.t) =
  List.concat_map
    (function C.Token t -> [ t ] | C.Tree t -> tokens_of t)
    tree.children

let parse src =
  let { Lexer.tokens; diagnostics = lex_diagnostics; comments = _ } =
    Lexer.run src
  in
  match Parser.parse_file tokens with
  | exception Parser.Stuck msg -> print_endline ("STUCK: " ^ msg)
  | tree, diagnostics ->
      print_string (C.Dump.to_string tree);
      let expected =
        List.filter (fun (t : Token.t) -> t.kind <> Token.Eof) tokens
      in
      if tokens_of tree <> expected then print_endline "LOSSY: tokens missing";
      List.iter
        (fun d -> print_endline (Source.Diagnostic.render ~file:"t" ~src d))
        (lex_diagnostics @ diagnostics)
