exception Changed_program

let width = 80

let comments source (lexed : Lexer.result) =
  List.map
    (fun span -> String.trim (Source.Span.text source span))
    lexed.comments

let kinds (lexed : Lexer.result) =
  List.map (fun (token : Token.t) -> token.kind) lexed.tokens

let same_program source lexed formatted =
  let relexed = Lexer.run formatted in
  kinds lexed = kinds relexed
  && comments source lexed = comments formatted relexed

let end_of_file (lexed : Lexer.result) =
  match List.rev lexed.tokens with
  | eof :: _ -> eof
  | [] -> invalid_arg "Formatter: the lexer gave no end of file"

let format source =
  let lexed = Lexer.run source in
  let tree, diagnostics = Parser.parse_file lexed.tokens in
  match
    List.filter Source.Diagnostic.is_error (lexed.diagnostics @ diagnostics)
  with
  | _ :: _ as errors -> Error errors
  | [] ->
      let formatted =
        Layout.file ~source (Trivia.make source lexed) tree
          ~eof:(end_of_file lexed)
        |> Doc.render ~width
      in
      if same_program source lexed formatted then Ok formatted
      else raise Changed_program
