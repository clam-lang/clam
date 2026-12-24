module C = Cst

let tokens_of = C.Tokens.of_tree

(* Only what went wrong: nothing is printed for text that parses cleanly. *)
let errors src =
  let { Lexer.tokens; diagnostics = lex_diagnostics; comments = _ } =
    Lexer.run src
  in
  match Parser.parse_file tokens with
  | exception Parser.Stuck msg -> Format.printf "STUCK: %s@." msg
  | tree, diagnostics ->
      let expected =
        List.filter (fun (t : Token.t) -> t.kind <> Token.Eof) tokens
      in
      if tokens_of tree <> expected then print_endline "LOSSY: tokens missing";
      lex_diagnostics @ diagnostics
      |> List.iter (fun d ->
          print_endline (Source.Diagnostic.render ~file:"t" ~src d))

let parse src =
  let { Lexer.tokens; diagnostics = lex_diagnostics; comments = _ } =
    Lexer.run src
  in
  match Parser.parse_file tokens with
  | exception Parser.Stuck msg -> Format.printf "STUCK: %s@." msg
  | tree, diagnostics ->
      print_string (C.Dump.to_string tree);
      let expected =
        List.filter (fun (t : Token.t) -> t.kind <> Token.Eof) tokens
      in
      if tokens_of tree <> expected then print_endline "LOSSY: tokens missing";
      lex_diagnostics @ diagnostics
      |> List.iter (fun d ->
          print_endline (Source.Diagnostic.render ~file:"t" ~src d))
