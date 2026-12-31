module Types = Linol.Lsp.Types

let at (doc : Document.t) position =
  match doc.analysis with
  | Ok analysis -> (
      let offset = Text_pos.offset doc.positions position in
      match
        ( Semantic.Cursor.at analysis offset,
          Semantic.Cursor.word_at analysis offset )
      with
      | Some cursor, Some word ->
          let context = Identity.context doc in
          let identity (named : Semantic.Cursor.t) =
            Identity.of_subject context analysis named.subject
          in
          let wanted = identity cursor in
          Semantic.Cursor.named analysis word
          |> List.filter (fun named -> Identity.same wanted (identity named))
          |> List.map (fun ({ span; _ } : Semantic.Cursor.t) ->
              Types.DocumentHighlight.create
                ~range:(Text_pos.range doc.positions span)
                ())
      | Some _, None | None, _ -> [])
  | Error _ -> []
