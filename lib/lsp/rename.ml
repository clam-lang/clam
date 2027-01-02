module Types = Linol.Lsp.Types

let prepare workspace (doc : Document.t) position =
  Semantic.Rename.prepare workspace (Document.path doc)
    (Text_pos.offset doc.positions position)
  |> Result.map (Text_pos.range doc.positions)
  |> Result.map_error Semantic.Rename.refusal_message

let text_edits (doc : Document.t) ~new_name
    ({ path; text; spans } : Semantic.Rename.file_edits) =
  let positions = Text_pos.make (Text_pos.encoding doc.positions) text in
  ( Document.uri_of doc path,
    List.map
      (fun span ->
        Types.TextEdit.create
          ~range:(Text_pos.range positions span)
          ~newText:new_name)
      spans )

let edit workspace (doc : Document.t) position ~new_name =
  Semantic.Rename.at workspace (Document.path doc)
    (Text_pos.offset doc.positions position)
    ~new_name
  |> Result.map (fun files ->
      Types.WorkspaceEdit.create
        ~changes:(List.map (text_edits doc ~new_name) files)
        ())
  |> Result.map_error Semantic.Rename.refusal_message
