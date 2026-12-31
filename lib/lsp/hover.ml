module Types = Linol.Lsp.Types

let at workspace (doc : Document.t) position =
  Semantic.Summary.at workspace (Document.path doc)
    (Text_pos.offset doc.positions position)
  |> Option.map (fun ({ span; text } : Semantic.Summary.t) ->
      let value = Format.asprintf {|```clam
%s
```|} text in
      Types.Hover.create
        ~contents:
          (`MarkupContent (Types.MarkupContent.create ~kind:Markdown ~value))
        ~range:(Text_pos.range doc.positions span)
        ())
