module Types = Linol.Lsp.Types

let location (doc : Document.t)
    ({ path; text; span; written_in = _ } : Semantic.Definition.target) =
  let positions = Text_pos.make (Text_pos.encoding doc.positions) text in
  Types.Location.create ~uri:(Document.uri_of doc path)
    ~range:(Text_pos.range positions span)

let at goal workspace (doc : Document.t) position =
  Semantic.Definition.at goal workspace (Document.path doc)
    (Text_pos.offset doc.positions position)
  |> List.map (location doc)
