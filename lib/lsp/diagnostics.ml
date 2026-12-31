module Types = Linol.Lsp.Types
module Diagnostic = Source.Diagnostic

let severity : Diagnostic.severity -> Types.DiagnosticSeverity.t = function
  | Error -> Error
  | Warning -> Warning

let span : Diagnostic.location -> Source.Span.t = function
  | In_file ->
      Source.Span.make Source.Offset.start_of_file Source.Offset.start_of_file
  | At span -> span

let message (d : Diagnostic.t) =
  (d.message :: Option.to_list d.label)
  @ List.map (Format.asprintf "%a" Diagnostic.pp_note) d.notes
  |> String.concat "\n"

let related (doc : Document.t) (span, message) =
  let range = Text_pos.range doc.positions span in
  Types.DiagnosticRelatedInformation.create ~message
    ~location:(Types.Location.create ~uri:doc.uri ~range)

let convert (doc : Document.t) (d : Diagnostic.t) =
  Types.Diagnostic.create ~source:"clam" ~severity:(severity d.severity)
    ~range:(Text_pos.range doc.positions (span d.location))
    ~message:(`String (message d))
    ~relatedInformation:(List.map (related doc) d.related)
    ()

let of_document (doc : Document.t) =
  match doc.analysis with
  | Ok { diagnostics; _ } -> List.map (convert doc) diagnostics
  | Error failure -> [ convert doc (Diagnostic.file_error failure) ]
