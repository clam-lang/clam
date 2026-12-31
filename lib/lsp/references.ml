module Types = Linol.Lsp.Types

let locations (doc : Document.t)
    ({ path; text; names } : Semantic.References.file_references) =
  let uri = Document.uri_of doc path in
  let positions = Text_pos.make (Text_pos.encoding doc.positions) text in
  List.map
    (fun span ->
      Types.Location.create ~uri ~range:(Text_pos.range positions span))
    names

let at ~include_declaration workspace (doc : Document.t) position =
  Semantic.References.in_workspace workspace ~include_declaration
    (Document.path doc)
    (Text_pos.offset doc.positions position)
  |> List.concat_map (locations doc)
