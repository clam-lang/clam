type outcome =
  | Formatted of string
  | Turned_off
  | Wrong_comment of Source.Diagnostic.t list
  | Invalid of Source.Diagnostic.t list

exception Changed_program

module Options = struct
  type width = Doc.width = Columns of int | Unbounded
  type indentation = Doc.indentation = Spaces of int | Tabs of int
  type t = { width : width; indentation : indentation }

  let default = { width = Columns 80; indentation = Spaces 4 }

  let indentation_of (editorconfig : Editorconfig.t) ~fallback =
    let fallback_columns = match fallback with Spaces n | Tabs n -> n in
    let columns setting = Option.value setting ~default:fallback_columns in
    match (editorconfig.indent_style, fallback) with
    | Some Tab, _ -> Tabs (columns editorconfig.tab_width)
    | Some Space, _ -> Spaces (columns editorconfig.indent_size)
    | None, Spaces _ -> Spaces (columns editorconfig.indent_size)
    | None, Tabs _ -> Tabs (columns editorconfig.tab_width)

  let width_of (editorconfig : Editorconfig.t) ~fallback =
    match editorconfig.max_line_length with
    | Some (Columns n) -> Columns n
    | Some Off -> Unbounded
    | None -> fallback

  let with_editorconfig editorconfig fallback =
    {
      width = width_of editorconfig ~fallback:fallback.width;
      indentation = indentation_of editorconfig ~fallback:fallback.indentation;
    }

  let for_file path = with_editorconfig (Editorconfig.for_file path) default
end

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

let format_parsed (options : Options.t) source lexed tree =
  let formatted =
    Layout.file ~source (Trivia.make source lexed) tree ~eof:(end_of_file lexed)
    |> Doc.render ~width:options.width ~indentation:options.indentation
  in
  if same_program source lexed formatted then formatted
  else raise Changed_program

let format options source =
  let lexed = Lexer.run source in
  match Control_comment.read source lexed with
  | Error errors -> Wrong_comment errors
  | Ok Off -> Turned_off
  | Ok On -> (
      let tree, diagnostics = Parser.parse_file lexed.tokens in
      match
        List.filter Source.Diagnostic.is_error (lexed.diagnostics @ diagnostics)
      with
      | _ :: _ as errors -> Invalid errors
      | [] -> Formatted (format_parsed options source lexed tree))
