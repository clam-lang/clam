module Types = Linol.Lsp.Types

type target = { file : Driver.file; span : Source.Span.t }

let in_function (analysis : Driver.analysis) symbol =
  Resolve.definition_start symbol analysis.uses
  |> Option.and_then (fun start ->
      Cst.Node.token_at_offset start (Ast.syntax analysis.root.tree))
  |> Option.map (fun (at : Cst.Node.token) ->
      { file = analysis.root; span = at.token.span })

(* The last declaration, as that is where a function that is declared first has
   its body. *)
let in_file symbol file =
  Declarations.in_file file |> List.rev
  |> List.find_map (fun (declared, (token : Token.t)) ->
      if Symbol.equal declared symbol then Some { file; span = token.span }
      else None)

(* The root comes first, so its own definitions are found before its
   interface's declarations. *)
let of_symbol (analysis : Driver.analysis) symbol =
  match in_function analysis symbol with
  | Some target -> Some target
  | None -> List.find_map (in_file symbol) analysis.files

let of_module (analysis : Driver.analysis) module_ =
  analysis.files
  |> List.find_opt (fun (file : Driver.file) ->
      Symbol.Module_id.equal (Modules.id file.names) (Modules.id module_))
  |> Option.map (fun file -> { file; span = Source.Span.make 0 0 })

let location encoding { file; span } =
  Types.Location.create
    ~uri:(Types.DocumentUri.of_path (Path.to_string file.path))
    ~range:(Text_pos.range (Text_pos.make encoding file.text) span)

let at (doc : Document.t) position =
  Result.to_option doc.analysis
  |> Option.and_then (fun analysis ->
      Cursor.at analysis (Text_pos.offset doc.positions position)
      |> Option.and_then (fun ({ subject; _ } : Cursor.t) ->
          match subject with
          | Symbol symbol -> of_symbol analysis symbol
          | Module module_ -> of_module analysis module_))
  |> Option.map (location (Text_pos.encoding doc.positions))
