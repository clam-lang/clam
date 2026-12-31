module G = Grace

type file = { name : string; text : string; lines : Source.Lines.t }

(* Grace takes a single byte after the last label of a line for its newline, and
   does not draw it. So a last line that has no newline is given one, which is
   after everything that a span covers and moves no position. *)
let end_last_line text =
  if String.ends_with ~suffix:"\n" text then text else text ^ "\n"

let file ~name text =
  let text = end_last_line text in
  { name = Path.to_string name; text; lines = Source.Lines.of_text text }

(* Grace, the library that draws, finds the lines of its whole source again for
   each diagnostic. So it is given only those that it draws, after as many empty
   ones as come before them, which keep the line numbers right. For a mistake in
   line 1000:

     line        the file            what Grace is given
     1 to 998    998 lines           998 newlines
     999, ...    the lines around    the same lines
                 the mistake
     the rest    more lines          nothing

   The empty lines take no memory: [unsafe_get] makes them as they are read. *)
type excerpt = {
  source : G.Source.t;
  shift : int;  (** from an offset in the file to one in the source *)
}

let excerpt { name; text; lines } (spans : Source.Span.t list) =
  let end_of_text = Source.Offset.end_of_text text in
  let line_of offset = (Source.Lines.position lines offset).line in
  let first, last =
    spans
    |> List.fold ~init:(end_of_text, Source.Offset.start_of_file)
         (fun (first, last) (sp : Source.Span.t) ->
           (Source.Offset.min first sp.start, Source.Offset.max last sp.stop))
  in
  (* Grace can also draw the line before and the line after. *)
  let first = max 1 (line_of first - 1) in
  let start =
    Source.Lines.start lines first
    |> Option.value ~default:Source.Offset.start_of_file
  in
  let stop =
    Source.Lines.start lines (line_of last + 3)
    |> Option.value ~default:end_of_text
  in
  let shift = first - 1 - Source.Offset.to_int start in
  let unsafe_get i = if i < first - 1 then '\n' else text.[i - shift] in
  let source : G.Source.t =
    `Reader
      {
        id = 0;
        name = Some name;
        length = Source.Offset.to_int stop + shift;
        unsafe_get;
      }
  in
  { source; shift }

(* The part of a span that is in the file. *)
let clamp { text; _ } (sp : Source.Span.t) =
  let within offset =
    Source.Offset.max Source.Offset.start_of_file
      (Source.Offset.min offset (Source.Offset.end_of_text text))
  in
  let start = within sp.start in
  Source.Span.make start (Source.Offset.max start (within sp.stop))

let render file (d : Source.Diagnostic.t) =
  let { source; shift } =
    (match d.location with
      | At span -> span :: List.map (fun (span, _) -> span) d.related
      | In_file -> [])
    |> List.map (clamp file)
    |> excerpt file
  in
  let range span =
    let { Source.Span.start; stop } = clamp file span in
    G.Range.create ~source
      (G.Byte_index.of_int (Source.Offset.to_int start + shift))
      (G.Byte_index.of_int (Source.Offset.to_int stop + shift))
  in
  (* Grace cannot draw a label that touches the primary one, so what such a
     label says is given as a note. *)
  let apart, touching =
    match d.location with
    | At span ->
        d.related
        |> List.partition (fun ((sp : Source.Span.t), _) ->
            Source.Offset.compare sp.stop span.start < 0
            || Source.Offset.compare span.stop sp.start < 0)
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
      | In_file -> [ Format.asprintf "in %s" file.name ]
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
    { Grace_ansi_renderer.Config.default with use_ansi = Some false }
  in
  Format.asprintf "%a"
    (fun ppf d -> Grace_ansi_renderer.pp_diagnostic ~config ppf d)
    diagnostic
