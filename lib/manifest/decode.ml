type error =
  | Syntax of { position : (int * int) option; message : string }
  | Missing_key of string list
  | Conflicting_keys of string * string
  | Unknown_key of string
  | Wrong_type of { key : string; expected : string }
  | Invalid_value of { key : string; value : string; rule : string }

type step = Key of string | Index of int

(* What leads to a value, the last one first: `workspace.members[1]` is
   [[ Index 1; Key "members"; Key "workspace" ]]. *)
type path = step list
type 'a t = path -> Otoml.t -> ('a, error) result

(* [keys] is every key that [read] looks for, so that {!table} can tell which
   ones are unknown. *)
type 'a fields = {
  keys : string list;
  read : path -> (string * Otoml.t) list -> ('a, error) result;
}

let ( let* ) = Result.bind

let rec show = function
  | [] -> ""
  | [ Key key ] -> Otoml.string_of_path [ key ]
  | Key key :: above ->
      Format.asprintf "%s.%s" (show above) (Otoml.string_of_path [ key ])
  | Index index :: above -> Format.asprintf "%s[%d]" (show above) index

(* The value as [get] reads it, or an error that something else is
   [expected]. *)
let typed ~expected get path value =
  Otoml.get_opt get value
  |> Option.to_result ~none:(Wrong_type { key = show path; expected })

let text ~rule of_string path value =
  let* value =
    typed ~expected:"a string" (Otoml.get_string ~strict:true) path value
  in
  of_string value
  |> Option.to_result ~none:(Invalid_value { key = show path; value; rule })

let map f decode path value = decode path value |> Result.map f

(* Stops at the first error. *)
let list decode path value =
  let* elements =
    typed ~expected:"an array" (Otoml.get_array ~strict:true Fun.id) path value
  in
  let rec read index = function
    | [] -> Ok []
    | element :: rest ->
        let* first = decode (Index index :: path) element in
        let* rest = read (index + 1) rest in
        Ok (first :: rest)
  in
  read 0 elements

let one_of choices =
  let keys = List.map (fun (key, _) -> key) choices in
  let read path fields =
    let show_key key = show (Key key :: path) in
    let given (key, decode) =
      List.find_opt (fun (name, _) -> String.equal name key) fields
      |> Option.map (fun (_, value) ->
          (key, fun () -> decode (Key key :: path) value))
    in
    match List.filter_map given choices with
    | [ (_, read_value) ] -> read_value ()
    | [] -> Error (Missing_key (List.map show_key keys))
    | (first, _) :: (second, _) :: _ ->
        Error (Conflicting_keys (show_key first, show_key second))
  in
  { keys; read }

let required key decode = one_of [ (key, decode) ]

let ( let+ ) fields f =
  {
    fields with
    read = (fun path table -> fields.read path table |> Result.map f);
  }

let table { keys; read } path value =
  let* fields = typed ~expected:"a table" Otoml.get_table path value in
  let keys = String.Set.of_list keys in
  let is_known (key, _) = String.Set.mem key keys in
  match List.find_opt (fun field -> not (is_known field)) fields with
  | Some (key, _) -> Error (Unknown_key (show (Key key :: path)))
  | None -> read path fields

let parse text =
  let syntax position message = Error (Syntax { position; message }) in
  match Otoml.Parser.from_string text with
  | document -> Ok document
  | exception Otoml.Parse_error (position, message) -> syntax position message
  | exception Otoml.Duplicate_key message -> syntax None message
  | exception Failure _ -> syntax None "a number is too large"

let run decode text =
  let* document = parse text in
  decode [] document

let pp_error ppf = function
  | Syntax { position = Some (line, column); message } ->
      Format.fprintf ppf "%s, at line %d, column %d" message line column
  | Syntax { position = None; message } -> Format.pp_print_string ppf message
  | Missing_key keys ->
      List.map (Format.asprintf "`%s`") keys
      |> String.concat " or "
      |> Format.fprintf ppf "missing key %s"
  | Conflicting_keys (first, second) ->
      Format.fprintf ppf "`%s` and `%s` cannot be in the same file" first second
  | Unknown_key key -> Format.fprintf ppf "unknown key `%s`" key
  | Wrong_type { key; expected } ->
      Format.fprintf ppf "expected `%s` to be %s" key expected
  | Invalid_value { key; value; rule } ->
      Format.fprintf ppf {|invalid `%s`: `%s`
    = note: %s|} key value rule
