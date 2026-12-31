module Types = Linol.Lsp.Types

let at (doc : Document.t) position =
  match doc.analysis with
  | Ok analysis -> (
      let offset = Text_pos.offset doc.positions position in
      match Cursor.at analysis offset with
      | Some cursor ->
          let context = Identity.context doc in
          let identity (named : Cursor.t) =
            Identity.of_subject context analysis named.subject
          in
          let wanted = identity cursor in
          Cursor.names_like analysis offset
          |> List.filter (fun named -> Identity.same wanted (identity named))
          |> List.map (fun ({ span; _ } : Cursor.t) ->
              Types.DocumentHighlight.create
                ~range:(Text_pos.range doc.positions span)
                ())
      | None -> [])
  | Error _ -> []
