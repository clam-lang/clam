module G = Grace

let render ~color ~file ~src (d : Source.Diagnostic.t) =
  let file = Path.to_string file in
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
  (* Grace cannot draw a label that touches the primary one, so what such a
     label says is given as a note. *)
  let apart, touching =
    match d.location with
    | At span ->
        d.related
        |> List.partition (fun ((sp : Source.Span.t), _) ->
            sp.stop < span.start || span.stop < sp.start)
    | In_file -> ([], [])
  in
  let labels =
    match d.location with
    | At span ->
        G.Diagnostic.Label.primary ~range:(range span)
          (G.Diagnostic.Message.create (Option.value d.label ~default:""))
        :: (apart
           |> List.map (fun (sp, text) ->
               G.Diagnostic.Label.secondary ~range:(range sp)
                 (G.Diagnostic.Message.create text)))
    | In_file -> []
  in
  let severity =
    match d.severity with
    | Source.Diagnostic.Error -> G.Diagnostic.Severity.Error
    | Source.Diagnostic.Warning -> G.Diagnostic.Severity.Warning
  in
  let diagnostic =
    let where =
      match d.location with
      | At _ -> []
      | In_file -> [ Format.asprintf "in %s" file ]
    in
    let notes =
      where
      @ (d.notes
         @ List.map (fun (_, text) -> Source.Diagnostic.Note text) touching
        |> List.map (Format.asprintf "%a" Source.Diagnostic.pp_note))
      |> List.map G.Diagnostic.Message.create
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
