module G = Grace

let render ~color ~file ~src (d : Source.Diagnostic.t) =
  let source : G.Source.t = `String { name = Some file; content = src } in
  let len = String.length src in
  let clamp i = max 0 (min i len) in
  let range (sp : Source.Span.t) =
    let start = clamp sp.start in
    let stop = max start (clamp sp.stop) in
    G.Range.create ~source
      (G.Byte_index.of_int start)
      (G.Byte_index.of_int stop)
  in
  let labels =
    match d.location with
    | At span ->
        G.Diagnostic.Label.primary ~range:(range span)
          (G.Diagnostic.Message.create (Option.value d.label ~default:""))
        :: List.map
             (fun (sp, text) ->
               G.Diagnostic.Label.secondary ~range:(range sp)
                 (G.Diagnostic.Message.create text))
             d.related
    | In_file -> []
  in
  let severity =
    match d.severity with
    | Source.Diagnostic.Error -> G.Diagnostic.Severity.Error
    | Source.Diagnostic.Warning -> G.Diagnostic.Severity.Warning
  in
  let diagnostic =
    let notes =
      List.map G.Diagnostic.Message.create
        ((match d.location with At _ -> [] | In_file -> [ "in " ^ file ])
        @ d.notes)
    in
    G.Diagnostic.create ~notes ~labels severity
      (G.Diagnostic.Message.create d.message)
  in
  let config =
    { Grace_ansi_renderer.Config.default with use_ansi = Some color }
  in
  Format.asprintf "%a"
    (fun ppf d -> Grace_ansi_renderer.pp_diagnostic ~config ppf d)
    diagnostic
