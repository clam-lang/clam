open Source

type result = {
  tokens : Token.t list;
  diagnostics : Diagnostic.t list;
  comments : Span.t list;
}

(* A token as the scanner finds it, in the spliced text. *)
type scanned = { kind : Token.kind; span : Span.t; spacing : Token.spacing }

(* [prev_stop] is where the token before this one ends. *)
let spacing ~prev_stop ~start : Token.spacing =
  match prev_stop with
  | Some stop when Offset.equal stop start -> Joined
  | Some _ | None -> Spaced

(* Every token of the text, with [Eof] at the end. Each step skips what is
   between tokens and then takes one. What is skipped as a mistake leaves
   [prev_stop] as it was, so the token after it is not [Joined] to the one
   before it. *)
let scan (st : Scan.state) =
  let lexbuf = Lexing.from_string st.src in
  let rec loop prev_stop acc =
    Scan.trivia st lexbuf;
    let start = Scan.lexeme_end lexbuf in
    match Scan.token st lexbuf with
    | Scan.End ->
        { kind = Eof; span = Span.make start start; spacing = Spaced } :: acc
    | Scan.Skip -> loop prev_stop acc
    | Scan.Tok kind ->
        let stop = Scan.lexeme_end lexbuf in
        let spacing = spacing ~prev_stop ~start in
        loop (Some stop) ({ kind; span = Span.make start stop; spacing } :: acc)
  in
  List.rev (loop None [])

(* A place in the source, with the number of its line and the offset that the
   line starts at. *)
type cursor = { offset : Offset.t; line : int; line_start : Offset.t }

(* Moves [cursor] on to [target], and counts the newlines on the way. *)
let rec advance src cursor target =
  if Offset.compare cursor.offset target >= 0 then cursor
  else
    let offset = Offset.add cursor.offset 1 in
    let cursor =
      if src.[Offset.to_int cursor.offset] = '\n' then
        { offset; line = cursor.line + 1; line_start = offset }
      else { cursor with offset }
    in
    advance src cursor target

(* Moves each token from the spliced text to the source, and gives it its line
   and column there. The tokens are in order, so one cursor goes through the
   source once for all of them. *)
let place src splice scanned =
  let step (cursor, placed) { kind; span; spacing } =
    let span = Splice.span splice span in
    let cursor = advance src cursor span.start in
    let col = Offset.length ~from:cursor.line_start ~until:span.start in
    (cursor, { Token.kind; span; line = cursor.line; col; spacing } :: placed)
  in
  let start =
    {
      offset = Offset.start_of_file;
      line = 1;
      line_start = Offset.start_of_file;
    }
  in
  let _, placed = scanned |> List.fold ~init:(start, []) step in
  List.rev placed

(* Moves a diagnostic from the spliced text to the source. *)
let relocate splice (d : Diagnostic.t) =
  let location =
    match d.location with
    | In_file -> Diagnostic.In_file
    | At span -> At (Splice.span splice span)
  in
  let related =
    List.map (fun (span, text) -> (Splice.span splice span, text)) d.related
  in
  { d with location; related }

let run src =
  let splice = Splice.remove src in
  let st =
    {
      Scan.src = Splice.text splice;
      diagnostics = Diagnostics.create ();
      comments = [];
    }
  in
  let scanned = scan st in
  {
    tokens = place src splice scanned;
    diagnostics =
      List.map (relocate splice) (Diagnostics.to_list st.diagnostics);
    comments = List.rev_map (Splice.span splice) st.comments;
  }
