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

let not_implemented span what =
  error span (Format.asprintf "%s not implemented yet" what)

let not_decided ?notes span what =
  error ?notes span
    (Format.asprintf "%s not supported: the language has not decided this yet"
       what)

let file_error message =
  {
    severity = Error;
    location = In_file;
    message;
    label = None;
    notes = [];
    related = [];
  }

let is_error d = match d.severity with Error -> true | Warning -> false
let start d = match d.location with In_file -> 0 | At sp -> sp.start

let sort_by_position ds =
  List.stable_sort (fun a b -> Int.compare (start a) (start b)) ds

let shift by d =
  let move (sp : Span.t) = Span.make (sp.start + by) (sp.stop + by) in
  {
    d with
    location =
      (match d.location with In_file -> In_file | At sp -> At (move sp));
    related = List.map (fun (sp, text) -> (move sp, text)) d.related;
  }

let pp_severity ppf severity =
  Format.pp_print_string ppf
    (match severity with Error -> "error" | Warning -> "warning")

let pp_location ppf = function
  | In_file -> Format.pp_print_string ppf "file"
  | At span -> Span.pp ppf span

let pp ppf d =
  Format.fprintf ppf "%a %a: %s" pp_severity d.severity pp_location d.location
    d.message

let to_string = Format.asprintf "%a" pp

let line_col src offset =
  let line = ref 1 and line_start = ref 0 in
  for i = 0 to min offset (String.length src) - 1 do
    if src.[i] = '\n' then (
      incr line;
      line_start := i + 1)
  done;
  (!line, offset - !line_start + 1)

let render ~file ~src d =
  let pp_where ppf = function
    | In_file -> Format.pp_print_string ppf file
    | At (span : Span.t) ->
        let line, col = line_col src span.start in
        Format.fprintf ppf "%s:%d:%d" file line col
  in
  Format.asprintf "%a: %a: %s" pp_where d.location pp_severity d.severity
    d.message
