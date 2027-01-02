module Types = Linol.Lsp.Types

let protocol_kind : Semantic.Completion.kind -> Types.CompletionItemKind.t =
  function
  | Entity Function -> Function
  | Entity Variable -> Variable
  | Entity Type -> Struct
  | Entity Constant -> Constant
  | Module | Functor -> Module
  | Module_type -> Interface

let item range ({ name; text; kind } : Semantic.Completion.item) =
  Types.CompletionItem.create ~label:name ~kind:(protocol_kind kind)
    ~textEdit:(`TextEdit (Types.TextEdit.create ~range ~newText:text))
    ()

let at workspace (doc : Document.t) position =
  let items =
    match
      Semantic.Completion.at workspace (Document.path doc)
        (Text_pos.offset doc.positions position)
    with
    | None -> []
    | Some { replaces; items } ->
        List.map (item (Text_pos.range doc.positions replaces)) items
  in
  Types.CompletionList.create ~isIncomplete:false ~items ()
