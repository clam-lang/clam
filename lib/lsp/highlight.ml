module Types = Linol.Lsp.Types

let at workspace (doc : Document.t) position =
  Semantic.References.in_file workspace (Document.path doc)
    (Text_pos.offset doc.positions position)
  |> List.map (fun span ->
      Types.DocumentHighlight.create
        ~range:(Text_pos.range doc.positions span)
        ())
