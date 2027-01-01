type presence = Open | Saved | Closed
type file = { path : Path.t; presence : presence; text : string }
type mark = { path : Path.t; span : Source.Span.t; label : string }
type t = { files : file list; marks : mark list }

let is_open = function Open | Saved -> true | Closed -> false
let default_path = Path.of_string "main.clm"

(* The lines of [text], each with its newline. The last one has none if [text]
   does not end with one. *)
let lines_of text =
  match List.rev (String.split_on_char '\n' text) with
  | [] -> []
  | last :: others ->
      let others = List.rev_map (fun line -> line ^ "\n") others in
      if String.equal last "" then others else others @ [ last ]

let without_newline line =
  if String.ends_with ~suffix:"\n" line then
    String.sub line 0 (String.length line - 1)
  else line

(* What a mark points at in its line: the column of the first [^], from 0, and
   how many there are. A [|] is none. *)
type pointer = { column : int; width : int }

let count_from line from char =
  let rec count i =
    if i < String.length line && Char.equal line.[i] char then count (i + 1)
    else i - from
  in
  count from

let skip_spaces line from = from + count_from line from ' '

let starts_at line from prefix =
  from + String.length prefix <= String.length line
  && String.equal (String.sub line from (String.length prefix)) prefix

(* The [^^^] or the [|] that starts at [from], and where it ends. *)
let pointer_at line from =
  if from >= String.length line then None
  else
    match line.[from] with
    | '^' ->
        let width = count_from line from '^' in
        Some ({ column = from; width }, from + width)
    | '|' -> Some ({ column = from; width = 0 }, from + 1)
    | _ -> None

let rest_of line from =
  String.trim (String.sub line from (String.length line - from))

(* [// ^^^ label], or [^^^ // label] for the first two columns. *)
let mark_of_line line =
  let first = skip_spaces line 0 in
  let label_after pointer from =
    match rest_of line from with "" -> None | label -> Some (pointer, label)
  in
  if starts_at line first "//" then
    match pointer_at line (skip_spaces line (first + 2)) with
    | Some (pointer, stop) when starts_at line stop " " ->
        label_after pointer stop
    | Some _ | None -> None
  else
    match pointer_at line first with
    | Some (pointer, stop) ->
        let comment = skip_spaces line stop in
        if stop < comment && starts_at line comment "// " then
          label_after pointer (comment + 2)
        else None
    | None -> None

let presence_of_word path = function
  | "" -> Open
  | "saved" -> Saved
  | "closed" -> Closed
  | word ->
      invalid_arg
        (Format.asprintf "%a: `%s` is not `saved` or `closed`" Path.pp path word)

(* The path and the presence of a line [//- /PATH WORD], or [None] for a line
   that starts no file. *)
let header_of_line line =
  if String.starts_with ~prefix:"//- /" line then
    let header = rest_of (without_newline line) 5 in
    let path, word =
      match String.index_opt header ' ' with
      | Some space -> (String.sub header 0 space, rest_of header (space + 1))
      | None -> (header, "")
    in
    let path = Path.of_string path in
    Some (path, presence_of_word path word)
  else None

(* The lines of one file, up to the next header. *)
type section = { path : Path.t; presence : presence; lines : string list }

let sections lines =
  let close path presence lines = { path; presence; lines = List.rev lines } in
  let rec split current lines =
    match (lines, current) with
    | [], (path, presence, taken) -> [ close path presence taken ]
    | line :: rest, (path, presence, taken) -> (
        match header_of_line line with
        | Some (next, presence') ->
            close path presence taken :: split (next, presence', []) rest
        | None -> split (path, presence, line :: taken) rest)
  in
  match lines with
  | first :: rest -> (
      match header_of_line first with
      | Some (path, presence) -> split (path, presence, []) rest
      | None -> split (default_path, Open, []) lines)
  | [] -> [ { path = default_path; presence = Open; lines = [] } ]

(* A line of the text, as far as the marks under it need it. *)
type text_line = { start : int; length : int }

let file_of_section { path; presence; lines } =
  let text = Buffer.create 256 in
  let mark line_above ({ column; width }, label) =
    match line_above with
    | None ->
        invalid_arg
          (Format.asprintf "%a: a mark `%s` with no line above it" Path.pp path
             label)
    | Some { start; length } ->
        let limit = if width = 0 then length + 1 else length in
        if column + width > limit then
          invalid_arg
            (Format.asprintf "%a: the mark `%s` goes past the end of its line"
               Path.pp path label);
        let offset = Source.Offset.of_int (start + column) in
        {
          path;
          span = Source.Span.make offset (Source.Offset.add offset width);
          label;
        }
  in
  let marks, _ =
    List.fold_left
      (fun (marks, line_above) line ->
        match mark_of_line (without_newline line) with
        | Some pointed -> (mark line_above pointed :: marks, line_above)
        | None ->
            let start = Buffer.length text in
            Buffer.add_string text line;
            ( marks,
              Some { start; length = String.length (without_newline line) } ))
      ([], None) lines
  in
  ({ path; presence; text = Buffer.contents text }, List.rev marks)

let parse fixture =
  let files, marks =
    sections (lines_of fixture) |> List.map file_of_section |> List.split
  in
  { files; marks = List.concat marks }

let header ({ path; presence; _ } : file) =
  let word =
    match presence with Open -> "" | Saved -> " saved" | Closed -> " closed"
  in
  Format.asprintf "//- /%a%s\n" Path.pp path word

let draw_mark buffer ~line_start { span; label; path } =
  if String.contains label '\n' then
    invalid_arg
      (Format.asprintf "%a: a label with a newline: %S" Path.pp path label);
  let column = Source.Offset.length ~from:line_start ~until:span.start in
  let width = Source.Offset.length ~from:span.start ~until:span.stop in
  let pointer = if width = 0 then "|" else String.make width '^' in
  if column >= 2 then
    Printf.bprintf buffer "//%s%s %s\n"
      (String.make (column - 2) ' ')
      pointer label
  else
    Printf.bprintf buffer "%s%s // %s\n" (String.make column ' ') pointer label

let compare_marks (a : mark) (b : mark) =
  match Source.Offset.compare a.span.start b.span.start with
  | 0 -> (
      match Source.Offset.compare a.span.stop b.span.stop with
      | 0 -> String.compare a.label b.label
      | order -> order)
  | order -> order

(* The marks of a file, under the line that has the start of each. A line has
   the offsets from its start up to its newline, and the last one also the end
   of the text, after its newline. *)
let draw_file buffer ({ path; text; _ } : file) marks =
  let marks =
    List.filter (fun (mark : mark) -> Path.equal mark.path path) marks
    |> List.sort compare_marks
  in
  let lines = lines_of text in
  let last = List.length lines - 1 in
  let rest =
    List.fold_left
      (fun (marks, start, index) line ->
        Buffer.add_string buffer line;
        let line_start = Source.Offset.of_int start in
        let stop = start + String.length line in
        let limit = if index = last then stop else stop - 1 in
        let under, rest =
          List.partition
            (fun (mark : mark) -> Source.Offset.to_int mark.span.start <= limit)
            marks
        in
        List.iter (draw_mark buffer ~line_start) under;
        (rest, stop, index + 1))
      (marks, 0, 0) lines
  in
  match rest with
  | [], _, _ -> ()
  | mark :: _, _, _ ->
      invalid_arg
        (Format.asprintf "%a: the mark `%s` at %a is in no line" Path.pp path
           mark.label Source.Span.pp mark.span)

let render { files; marks } =
  let buffer = Buffer.create 1024 in
  let one_default_file =
    match files with
    | [ { path; presence = Open; _ } ] -> Path.equal path default_path
    | [] | [ { presence = Saved | Closed; _ } ] | _ :: _ :: _ -> false
  in
  List.iter
    (fun (file : file) ->
      if not one_default_file then Buffer.add_string buffer (header file);
      draw_file buffer file marks)
    files;
  Buffer.contents buffer

let in_directory ~prefix { files; _ } f =
  Fs.with_temporary_directory ~prefix @@ fun directory ->
  List.iter
    (fun ({ path; presence; text } : file) ->
      match presence with
      | Open -> ()
      | Saved | Closed ->
          let path = Path.join directory path in
          Option.iter Fs.make_directory (Path.parent path);
          Fs.write path text)
    files;
  f directory
