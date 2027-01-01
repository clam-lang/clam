type presence = Open | Saved | Closed
type file = { path : Path.t; presence : presence; text : string }
type link = { path : Path.t; target : Path.t }
type mark = { path : Path.t; span : Source.Span.t; label : string }
type t = { files : file list; links : link list; marks : mark list }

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
   how many there are. A [|] is none. A column is a character of the line
   above, and the mark itself is ASCII, where a character is a byte. *)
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

(* What a line [//- /PATH WORD] starts: a file, where [WORD] says where it is,
   or a link, with [-> /TARGET] in the place of [WORD]. *)
type header = File of Path.t * presence | Link of link

let header_of_words path = function
  | "" -> File (path, Open)
  | "saved" -> File (path, Saved)
  | "closed" -> File (path, Closed)
  | words when String.starts_with ~prefix:"-> /" words ->
      Link { path; target = Path.of_string (rest_of words 4) }
  | words ->
      invalid_arg
        (Format.asprintf "%a: `%s` is not `saved`, `closed` or `-> /TARGET`"
           Path.pp path words)

(* What a line [//- /PATH WORD] starts, or [None] for a line that starts
   nothing. *)
let header_of_line line =
  if String.starts_with ~prefix:"//- /" line then
    let header = rest_of (without_newline line) 5 in
    let path, words =
      match String.index_opt header ' ' with
      | Some space -> (String.sub header 0 space, rest_of header (space + 1))
      | None -> (header, "")
    in
    Some (header_of_words (Path.of_string path) words)
  else None

(* The lines after a header, up to the next one. *)
type section = { header : header; lines : string list }

let sections lines =
  let rec split header taken lines =
    let close () = { header; lines = List.rev taken } in
    match lines with
    | [] -> [ close () ]
    | line :: rest -> (
        match header_of_line line with
        | Some next -> close () :: split next [] rest
        | None -> split header (line :: taken) rest)
  in
  match lines with
  | first :: rest -> (
      match header_of_line first with
      | Some header -> split header [] rest
      | None -> split (File (default_path, Open)) [] lines)
  | [] -> [ { header = File (default_path, Open); lines = [] } ]

(* The byte of [line] at which its character [column] starts, from 0, or
   [None] if [line] has fewer characters than [column]. The end of the line is
   the place after its last character. *)
let byte_of_column line column =
  let rec walk byte column =
    if column = 0 then Some byte
    else if byte >= String.length line then None
    else
      walk
        (byte + Uchar.utf_decode_length (String.get_utf_8_uchar line byte))
        (column - 1)
  in
  walk 0 column

(* The characters of [line] from the byte [from] up to the byte [until]. *)
let characters_between line ~from ~until =
  let rec count byte characters =
    if byte >= until then characters
    else
      count
        (byte + Uchar.utf_decode_length (String.get_utf_8_uchar line byte))
        (characters + 1)
  in
  count from 0

(* A line of the text, as far as the marks under it need it: where it starts
   in the text, and its characters, with its newline if it has one. *)
type text_line = { start : int; text : string }

(* The span that a mark points at in [line]. A [|] can point after the newline
   too, at the end of the file or the start of the next line. A [^] points at
   characters before the newline. *)
let span_under path { start; text } ({ column; width }, label) =
  let past_the_end () =
    invalid_arg
      (Format.asprintf "%a: the mark `%s` goes past the end of its line" Path.pp
         path label)
  in
  let characters = if width = 0 then text else without_newline text in
  match
    ( byte_of_column characters column,
      byte_of_column characters (column + width) )
  with
  | Some first, Some stop ->
      Source.Span.make
        (Source.Offset.of_int (start + first))
        (Source.Offset.of_int (start + stop))
  | None, _ | _, None -> past_the_end ()

let file_of_section path presence lines =
  let text = Buffer.create 256 in
  let mark line_above ((_, label) as pointed) =
    match line_above with
    | None ->
        invalid_arg
          (Format.asprintf "%a: a mark `%s` with no line above it" Path.pp path
             label)
    | Some line -> { path; span = span_under path line pointed; label }
  in
  let marks, _ =
    List.fold_left
      (fun (marks, line_above) line ->
        match mark_of_line (without_newline line) with
        | Some pointed -> (mark line_above pointed :: marks, line_above)
        | None ->
            let start = Buffer.length text in
            Buffer.add_string text line;
            (marks, Some { start; text = line }))
      ([], None) lines
  in
  ({ path; presence; text = Buffer.contents text }, List.rev marks)

type entry = File_entry of file * mark list | Link_entry of link

let entry_of_section { header; lines } =
  match (header, lines) with
  | File (path, presence), lines ->
      let file, marks = file_of_section path presence lines in
      File_entry (file, marks)
  | Link link, [] -> Link_entry link
  | Link { path; _ }, _ :: _ ->
      invalid_arg
        (Format.asprintf "%a: a link with lines after it" Path.pp path)

let parse fixture =
  let entries = List.map entry_of_section (sections (lines_of fixture)) in
  {
    files =
      List.filter_map
        (function File_entry (file, _) -> Some file | Link_entry _ -> None)
        entries;
    links =
      List.filter_map
        (function Link_entry link -> Some link | File_entry _ -> None)
        entries;
    marks =
      List.concat_map
        (function File_entry (_, marks) -> marks | Link_entry _ -> [])
        entries;
  }

let header ({ path; presence; _ } : file) =
  let word =
    match presence with Open -> "" | Saved -> " saved" | Closed -> " closed"
  in
  Format.asprintf "//- /%a%s\n" Path.pp path word

let link_header { path; target } =
  Format.asprintf "//- /%a -> /%a\n" Path.pp path Path.pp target

(* The mark of [span] under the line of [text] that starts at [line_start]. *)
let draw_mark buffer text ~line_start { span; label; path } =
  if String.contains label '\n' then
    invalid_arg
      (Format.asprintf "%a: a label with a newline: %S" Path.pp path label);
  let byte offset = Source.Offset.to_int offset in
  let column =
    characters_between text ~from:(byte line_start) ~until:(byte span.start)
  in
  let width =
    characters_between text ~from:(byte span.start) ~until:(byte span.stop)
  in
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
        List.iter (draw_mark buffer text ~line_start) under;
        (rest, stop, index + 1))
      (marks, 0, 0) lines
  in
  match rest with
  | [], _, _ -> ()
  | mark :: _, _, _ ->
      invalid_arg
        (Format.asprintf "%a: the mark `%s` at %a is in no line" Path.pp path
           mark.label Source.Span.pp mark.span)

let render { files; links; marks } =
  let buffer = Buffer.create 1024 in
  let one_default_file =
    List.is_empty links
    &&
    match files with
    | [ { path; presence = Open; _ } ] -> Path.equal path default_path
    | [] | [ { presence = Saved | Closed; _ } ] | _ :: _ :: _ -> false
  in
  List.iter (fun link -> Buffer.add_string buffer (link_header link)) links;
  List.iter
    (fun (file : file) ->
      if not one_default_file then Buffer.add_string buffer (header file);
      draw_file buffer file marks)
    files;
  Buffer.contents buffer

let write { files; links; _ } directory =
  List.iter
    (fun { path; target } ->
      let path = Path.join directory path in
      Option.iter Fs.make_directory (Path.parent path);
      Fs.symlink ~target:(Path.join directory target) path)
    links;
  List.iter
    (fun ({ path; presence; text } : file) ->
      match presence with
      | Open -> ()
      | Saved | Closed ->
          let path = Path.join directory path in
          Option.iter Fs.make_directory (Path.parent path);
          Fs.write path text)
    files
