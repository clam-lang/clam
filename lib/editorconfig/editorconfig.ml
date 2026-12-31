type indent_style = Tab | Space
type max_line_length = Columns of int | Off

type t = {
  indent_style : indent_style option;
  indent_size : int option;
  tab_width : int option;
  max_line_length : max_line_length option;
}

type key = Indent_style | Indent_size | Tab_width | Max_line_length

let key_of_string = function
  | "indent_style" -> Some Indent_style
  | "indent_size" -> Some Indent_size
  | "tab_width" -> Some Tab_width
  | "max_line_length" -> Some Max_line_length
  | _ -> None

type section = {
  glob : Glob.t;
  assignments : (key * string option) list;
      (** in the order of the lines, each value lowercased, [None] for [unset]
      *)
}

type file = { directory : Path.t; root : bool; sections : section list }

type line =
  | Section_header of string
  | Assignment of { key : string; value : string }
  | Ignored

let classify line =
  let line = String.trim line in
  let n = String.length line in
  if n = 0 || line.[0] = '#' || line.[0] = ';' then Ignored
  else if line.[0] = '[' && line.[n - 1] = ']' then
    Section_header (String.slice ~start:1 ~stop:(n - 1) line)
  else
    match String.index_opt line '=' with
    | Some i ->
        Assignment
          {
            key = String.lowercase_ascii (String.trim (String.take i line));
            value = String.trim (String.drop (i + 1) line);
          }
    | None -> Ignored

type parsing = {
  is_root : bool;
  finished : section list;  (** the last first *)
  current : section option;  (** with its assignments the last first *)
}

let finish_current parsing =
  match parsing.current with
  | None -> parsing.finished
  | Some section ->
      { section with assignments = List.rev section.assignments }
      :: parsing.finished

let assign parsing ~key ~value =
  let value = String.lowercase_ascii value in
  match parsing.current with
  | None -> (
      match key with
      | "root" -> { parsing with is_root = String.equal value "true" }
      | _ -> parsing)
  | Some section -> (
      match key_of_string key with
      | None -> parsing
      | Some key ->
          let value =
            match value with "unset" -> None | value -> Some value
          in
          let assignments = (key, value) :: section.assignments in
          { parsing with current = Some { section with assignments } })

let read_line parsing line =
  match classify line with
  | Ignored -> parsing
  | Section_header name ->
      let section = { glob = Glob.of_section_name name; assignments = [] } in
      { parsing with finished = finish_current parsing; current = Some section }
  | Assignment { key; value } -> assign parsing ~key ~value

let parse ~directory text =
  let parsing =
    String.split_on_char '\n' text
    |> List.fold
         ~init:{ is_root = false; finished = []; current = None }
         read_line
  in
  {
    directory;
    root = parsing.is_root;
    sections = List.rev (finish_current parsing);
  }

type values = {
  indent_style : string option;
  indent_size : string option;
  tab_width : string option;
  max_line_length : string option;
}
(** The value that the last section to set each property gave it. *)

let set (values : values) (key, value) =
  match key with
  | Indent_style -> { values with indent_style = value }
  | Indent_size -> { values with indent_size = value }
  | Tab_width -> { values with tab_width = value }
  | Max_line_length -> { values with max_line_length = value }

let set_from_file path values file =
  match Path.strip_prefix ~prefix:file.directory path with
  | None -> values
  | Some relative when Path.equal relative Path.here -> values
  | Some relative ->
      List.fold ~init:values
        (fun values section ->
          if Glob.matches section.glob relative then
            List.fold ~init:values set section.assignments
          else values)
        file.sections

(* At most 9 digits, as no editor has a use for more columns, and so that the
   number fits an [int] everywhere. *)
let columns text =
  if
    text <> ""
    && String.length text <= 9
    && String.for_all (fun c -> '0' <= c && c <= '9') text
  then match int_of_string text with 0 -> None | n -> Some n
  else None

let indent_style_of_string = function
  | "tab" -> Some Tab
  | "space" -> Some Space
  | _ -> None

type indent_size = Indent_columns of int | Indent_tab

let indent_size_of_string = function
  | "tab" -> Some Indent_tab
  | text -> Option.map (fun n -> Indent_columns n) (columns text)

let max_line_length_of_string = function
  | "off" -> Some Off
  | text -> Option.map (fun n -> Columns n) (columns text)

let typed (values : values) : t =
  let indent_style = Option.bind values.indent_style indent_style_of_string in
  let indent_size =
    match
      (Option.bind values.indent_size indent_size_of_string, indent_style)
    with
    | None, Some Tab -> Some Indent_tab
    | indent_size, (Some Tab | Some Space | None) -> indent_size
  in
  let tab_width =
    match (Option.bind values.tab_width columns, indent_size) with
    | None, Some (Indent_columns n) -> Some n
    | tab_width, (Some (Indent_columns _) | Some Indent_tab | None) -> tab_width
  in
  {
    indent_style;
    indent_size =
      (match indent_size with
      | Some (Indent_columns n) -> Some n
      | Some Indent_tab -> tab_width
      | None -> None);
    tab_width;
    max_line_length =
      Option.bind values.max_line_length max_line_length_of_string;
  }

let properties files path =
  List.fold
    ~init:
      {
        indent_style = None;
        indent_size = None;
        tab_width = None;
        max_line_length = None;
      }
    (set_from_file path) files
  |> typed

let file_name = ".editorconfig"

(* [files_upwards directory found] is [found] after the `.editorconfig` files
   of [directory] and those above it, up to one that is a root, the outermost
   first. *)
let rec files_upwards directory found =
  let path = Path.join directory (Path.of_string file_name) in
  let found, is_root =
    if Fs.exists path then
      let file = parse ~directory (Fs.read path) in
      (file :: found, file.root)
    else (found, false)
  in
  match (is_root, Path.parent directory) with
  | true, _ | false, None -> found
  | false, Some parent -> files_upwards parent found

let for_file path =
  let path = Fs.canonicalize_file path in
  let files =
    match Path.parent path with
    | Some directory -> files_upwards directory []
    | None -> []
  in
  properties files path
