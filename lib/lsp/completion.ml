module Types = Linol.Lsp.Types

let protocol_kind : Semantic.Completion.kind -> Types.CompletionItemKind.t =
  function
  | Entity Function -> Function
  | Entity Variable -> Variable
  | Entity Type -> Struct
  | Entity Constant -> Constant
  | Module | Functor -> Module
  | Module_type -> Interface
  | Member -> Field

(* What the edits of all items have in common. The main edit of an item puts
   [written] and then its name in the place of [range]. The editor compares the
   text in [range] with [filtered] and then the name. For the `.ag` of `p.ag`:

     p can be null    range `.ag`    filtered `.`    written `!.`
     p cannot be      range `ag`     both empty *)
type change = {
  range : Types.Range.t;
  filtered : string;
  written : string;
  additional : Types.TextEdit.t list;
}

let change positions
    ({ text; replaces; operator_edit; items = _ } : Semantic.Completion.t) =
  let range = Text_pos.range positions replaces in
  let word_alone = { range; filtered = ""; written = ""; additional = [] } in
  match operator_edit with
  | None -> word_alone
  | Some { operator; by } ->
      let operator_range = Text_pos.range positions operator in
      if operator_range.start.line = range.start.line then
        let between =
          Source.Span.make operator.stop replaces.start |> Source.Span.text text
        in
        {
          range = { range with start = operator_range.start };
          filtered = Source.Span.text text operator ^ between;
          written = by ^ between;
          additional = [];
        }
      else
        {
          word_alone with
          additional =
            [ Types.TextEdit.create ~range:operator_range ~newText:by ];
        }

(* Members are shown in the order that they are declared. An editor sorts the
   others by their names. *)
let sort_text index : Semantic.Completion.kind -> string option = function
  | Member -> Some (Format.sprintf "%06d" index)
  | Entity _ | Module | Functor | Module_type -> None

let item { range; filtered; written; additional } index
    ({ name; text; kind } : Semantic.Completion.item) =
  Types.CompletionItem.create ~label:name ~kind:(protocol_kind kind)
    ?sortText:(sort_text index kind)
    ?filterText:
      (if String.equal filtered "" then None else Some (filtered ^ name))
    ~textEdit:
      (`TextEdit (Types.TextEdit.create ~range ~newText:(written ^ text)))
    ?additionalTextEdits:
      (match additional with [] -> None | _ :: _ -> Some additional)
    ()

let at workspace (doc : Document.t) position =
  let items =
    match
      Semantic.Completion.at workspace (Document.path doc)
        (Text_pos.offset doc.positions position)
    with
    | None -> []
    | Some completion ->
        List.mapi (item (change doc.positions completion)) completion.items
  in
  Types.CompletionList.create ~isIncomplete:false ~items ()
