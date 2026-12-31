module Types = Linol.Lsp.Types

let at (doc : Document.t) position =
  match doc.analysis with
  | Ok analysis ->
      Cursor.occurrences analysis (Text_pos.offset doc.positions position)
      |> List.map (fun span ->
          Types.DocumentHighlight.create
            ~range:(Text_pos.range doc.positions span)
            ())
  | Error _ -> []
