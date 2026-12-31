type place = { file : Path.t; start : Source.Offset.t option; message : string }

type entry =
  | Printed of place
  | In_other_file of { place : place; text : string }

module Places = Set.Make (struct
  type t = place

  let compare = Stdlib.compare
end)

let place ~file ({ location; message; _ } : Source.Diagnostic.t) =
  let start =
    match location with At { start; stop = _ } -> Some start | In_file -> None
  in
  { file = Fs.canonicalize_file file; start; message }

(* The separators of ASCII, which no text has: one after each entry, and one
   between its fields. *)
let after_entry = '\x1e'
let between_fields = '\x1f'

let fields_of_place { file; start; message } =
  [
    Path.to_string file;
    Option.fold ~none:""
      ~some:(fun start -> string_of_int (Source.Offset.to_int start))
      start;
    message;
  ]

let fields = function
  | Printed place -> fields_of_place place
  | In_other_file { place; text } -> fields_of_place place @ [ text ]

let to_text entry =
  Format.asprintf "%s%c"
    (String.concat (String.make 1 between_fields) (fields entry))
    after_entry

let of_text entry =
  let place file start message =
    {
      file = Path.of_string file;
      start = Option.map Source.Offset.of_int (int_of_string_opt start);
      message;
    }
  in
  match String.split_on_char between_fields entry with
  | [ file; start; message ] -> Printed (place file start message)
  | [ file; start; message; text ] ->
      In_other_file { place = place file start message; text }
  | _ -> failwith "a file of errors that `clamc` did not write"

let write path entries =
  List.map to_text entries |> String.concat "" |> Fs.write path

let read path =
  Fs.read path
  |> String.split_on_char after_entry
  |> List.filter (fun text -> not (String.equal text ""))
  |> List.map of_text

let read_unprinted paths =
  let entries = List.concat_map read paths in
  let printed =
    entries
    |> List.filter_map (function
      | Printed place -> Some place
      | In_other_file _ -> None)
    |> Places.of_list
  in
  let add (seen, texts) = function
    | In_other_file { place; text } when not (Places.mem place seen) ->
        (Places.add place seen, text :: texts)
    | In_other_file _ | Printed _ -> (seen, texts)
  in
  let _, texts = List.fold ~init:(printed, []) add entries in
  List.rev texts
