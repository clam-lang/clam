module Types = Linol.Lsp.Types
module Lines = Source.Lines
module Offset = Source.Offset

type encoding = Utf8 | Utf16
type t = { encoding : encoding; text : string; lines : Lines.t }

let make encoding text = { encoding; text; lines = Lines.of_text text }
let encoding t = t.encoding

(* The code units that a byte adds. A code point of four bytes has two in
   UTF-16, and a byte that continues one has none. *)
let units encoding byte =
  match (encoding, Char.code byte) with
  | Utf8, _ -> 1
  | Utf16, code when code land 0xC0 = 0x80 -> 0
  | Utf16, code -> if code >= 0xF0 then 2 else 1

(* How many characters the editor counts from the start of a line to
   [offset]. *)
let character t ~line_start offset =
  Source.Span.text t.text (Source.Span.make line_start offset)
  |> String.fold_left (fun count byte -> count + units t.encoding byte) 0

let position t offset =
  let offset = Offset.min offset (Offset.end_of_text t.text) in
  let { Lines.line; column } = Lines.position t.lines offset in
  let line_start = Offset.add offset (-(column - 1)) in
  Types.Position.create ~line:(line - 1)
    ~character:(character t ~line_start offset)

(* Where a line ends, before the end-of-line itself. *)
let line_stop t line =
  match Lines.start t.lines (line + 1) with
  | Some next -> Offset.add next (-1)
  | None -> Offset.end_of_text t.text

(* Goes over the bytes of the line and counts down from the character. [left] is
   how many characters are still to go. At 0 it also skips bytes that continue a
   code point, so that the result is never inside of one. *)
let offset t (position : Types.Position.t) =
  let line = position.line + 1 in
  match Lines.start t.lines line with
  | None -> Offset.end_of_text t.text
  | Some start ->
      let stop = line_stop t line in
      let rec go offset left =
        if Offset.compare offset stop >= 0 then stop
        else
          let units = units t.encoding t.text.[Offset.to_int offset] in
          if left <= 0 && units > 0 then offset
          else go (Offset.add offset 1) (left - units)
      in
      go start position.character

let range t (span : Source.Span.t) =
  Types.Range.create ~start:(position t span.start) ~end_:(position t span.stop)
