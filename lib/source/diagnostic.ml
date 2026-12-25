type severity = Error | Warning
type location = In_file | At of Span.t
type note = Note of string | Help of string

type t = {
  severity : severity;
  location : location;
  message : string;
  label : string option;
  notes : note list;
  related : (Span.t * string) list;
}

let make severity ?label ?(notes = []) ?(related = []) span message =
  { severity; location = At span; message; label; notes; related }

let error = make Error
let warning = make Warning

let not_implemented span what =
  error span (Format.asprintf "%s not implemented yet" what)

let undecided = Note "the language has not decided this yet"

let not_decided ?(notes = []) span what =
  error ~notes:(undecided :: notes) span
    (Format.asprintf "%s not supported" what)

let redeclared ~what name span ~earlier =
  error span
    ~label:(Format.asprintf "`%s` redeclared here" name)
    ~related:
      [ (earlier, Format.asprintf "previous declaration of `%s` here" name) ]
    (Format.asprintf "the %s `%s` is declared multiple times" what name)

let file_error ?(notes = []) message =
  {
    severity = Error;
    location = In_file;
    message;
    label = None;
    notes;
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

let pp_note ppf = function
  | Note text -> Format.fprintf ppf "note: %s" text
  | Help text -> Format.fprintf ppf "help: %s" text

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

let render ~file ~src d =
  let pp_where ppf = function
    | In_file -> Format.pp_print_string ppf file
    | At (span : Span.t) ->
        let { Lines.line; column } =
          Lines.position (Lines.of_text src) span.start
        in
        Format.fprintf ppf "%s:%d:%d" file line column
  in
  Format.asprintf "%a: %a: %s" pp_where d.location pp_severity d.severity
    d.message
