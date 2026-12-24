open Source

type result = {
  tokens : Token.t list;
  diagnostics : Diagnostic.t list;
  comments : Span.t list;
}

(* A token as the scanner finds it, in the spliced text. *)
type scanned = { kind : Token.kind; span : Span.t; spacing : Token.spacing }

let spacing ~prev_stop ~start : Token.spacing =
  match prev_stop with
  | Some stop when stop = start -> Joined
  | Some _ | None -> Spaced

let scan (st : Scan.state) =
  let lexbuf = Lexing.from_string st.src in
  let rec loop prev_stop acc =
    Scan.trivia st lexbuf;
    let start = Lexing.lexeme_end lexbuf in
    match Scan.token st lexbuf with
    | Scan.End ->
        { kind = Eof; span = Span.make start start; spacing = Spaced } :: acc
    | Scan.Skip -> loop prev_stop acc
    | Scan.Tok kind ->
        let stop = Lexing.lexeme_end lexbuf in
        let spacing = spacing ~prev_stop ~start in
        loop (Some stop) ({ kind; span = Span.make start stop; spacing } :: acc)
  in
  List.rev (loop None [])

(* A place in the source and the line it is on. *)
type cursor = { offset : int; line : int; line_start : int }

let rec advance src cursor target =
  if cursor.offset >= target then cursor
  else
    let offset = cursor.offset + 1 in
    let cursor =
      if src.[cursor.offset] = '\n' then
        { offset; line = cursor.line + 1; line_start = offset }
      else { cursor with offset }
    in
    advance src cursor target

(* Tokens with their spans, lines and columns in the source. *)
let place src splice scanned =
  let step (cursor, placed) { kind; span; spacing } =
    let span = Splice.span splice span in
    let cursor = advance src cursor span.start in
    let col = span.start - cursor.line_start in
    (cursor, { Token.kind; span; line = cursor.line; col; spacing } :: placed)
  in
  let start = { offset = 0; line = 1; line_start = 0 } in
  let _, placed = List.fold_left step (start, []) scanned in
  List.rev placed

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
  let st = { Scan.src = Splice.text splice; diagnostics = []; comments = [] } in
  let scanned = scan st in
  {
    tokens = place src splice scanned;
    diagnostics = List.rev_map (relocate splice) st.diagnostics;
    comments = List.rev_map (Splice.span splice) st.comments;
  }
