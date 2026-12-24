type severity = Error | Warning
type location = In_file | At of Span.t

type t = {
  severity : severity;
  location : location;
  message : string;
  label : string option;
  notes : string list;
  related : (Span.t * string) list;
}

let make severity ?label ?(notes = []) ?(related = []) span message =
  { severity; location = At span; message; label; notes; related }

let error = make Error
let warning = make Warning

let file_error message =
  {
    severity = Error;
    location = In_file;
    message;
    label = None;
    notes = [];
    related = [];
  }

let start d = match d.location with In_file -> 0 | At sp -> sp.start

let sort_by_position ds =
  List.stable_sort (fun a b -> compare (start a) (start b)) ds

let shift by d =
  let move (sp : Span.t) = Span.make (sp.start + by) (sp.stop + by) in
  {
    d with
    location =
      (match d.location with In_file -> In_file | At sp -> At (move sp));
    related = List.map (fun (sp, text) -> (move sp, text)) d.related;
  }

let severity_to_string = function Error -> "error" | Warning -> "warning"

let to_string d =
  let where =
    match d.location with In_file -> "file" | At sp -> Span.to_string sp
  in
  Printf.sprintf "%s %s: %s" (severity_to_string d.severity) where d.message

let line_col src offset =
  let line = ref 1 and line_start = ref 0 in
  for i = 0 to min offset (String.length src) - 1 do
    if src.[i] = '\n' then (
      incr line;
      line_start := i + 1)
  done;
  (!line, offset - !line_start + 1)

let render ~file ~src d =
  let where =
    match d.location with
    | In_file -> file
    | At sp ->
        let line, col = line_col src sp.start in
        Printf.sprintf "%s:%d:%d" file line col
  in
  Printf.sprintf "%s: %s: %s" where (severity_to_string d.severity) d.message
