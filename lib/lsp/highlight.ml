module Types = Linol.Lsp.Types

let at (doc : Document.t) position =
  match doc.analysis with
  | Ok analysis -> (
      let offset = Text_pos.offset doc.positions position in
      match
        (Semantic.Name.at analysis offset, Semantic.Name.word_at analysis offset)
      with
      | Some cursor, Some word ->
          let context = Identity.context doc in
          let identity (named : Semantic.Name.t) =
            Identity.of_referent context analysis named.referent
          in
          let wanted = identity cursor in
          Semantic.Name.spelled analysis word
          |> List.filter (fun named -> Identity.same wanted (identity named))
          |> List.map (fun ({ span; _ } : Semantic.Name.t) ->
              Types.DocumentHighlight.create
                ~range:(Text_pos.range doc.positions span)
                ())
      | Some _, None | None, _ -> [])
  | Error _ -> []
