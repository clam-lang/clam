module C = Cst

(* Parses, hands the tree to [print], then prints what went wrong. *)
let check src ~print =
  let { Lexer.tokens; diagnostics = lex_diagnostics; comments = _ } =
    Lexer.run src
  in
  match Parser.parse_file tokens with
  | exception Parser.Stuck msg -> Format.printf "STUCK: %s@." msg
  | tree, diagnostics ->
      print tree;
      if not (C.Tokens.lossless tokens tree) then
        print_endline "LOSSY: tokens missing";
      lex_diagnostics @ diagnostics
      |> List.iter (fun d ->
          print_endline (Source.Diagnostic.render ~file:"t" ~src d))

(* Only what went wrong: nothing is printed for text that parses cleanly. *)
let errors src = check src ~print:ignore

let parse src =
  check src ~print:(fun tree -> print_string (C.Dump.to_string tree))
