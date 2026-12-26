type error =
  | Syntax of { position : (int * int) option; message : string }
  | Missing_key of string
  | Unknown_key of string
  | Wrong_type of { key : string; expected : string }
  | Invalid_value of { key : string; value : string; rule : string }

(* The keys that lead to a value, the last one first. *)
type path = string list
type 'a t = path -> Otoml.t -> ('a, error) result

type 'a fields = {
  keys : string list;
  read : path -> (string * Otoml.t) list -> ('a, error) result;
}

let ( let* ) = Result.bind
let show path = List.rev path |> Otoml.string_of_path

let typed ~expected get path value =
  Otoml.get_opt get value
  |> Option.to_result ~none:(Wrong_type { key = show path; expected })

let text ~rule of_string path value =
  let* value =
    typed ~expected:"a string" (Otoml.get_string ~strict:true) path value
  in
  of_string value
  |> Option.to_result ~none:(Invalid_value { key = show path; value; rule })

let required key decode =
  let read path fields =
    let path = key :: path in
    match List.find_opt (fun (name, _) -> String.equal name key) fields with
    | Some (_, value) -> decode path value
    | None -> Error (Missing_key (show path))
  in
  { keys = [ key ]; read }

let ( let+ ) fields f =
  {
    fields with
    read = (fun path table -> fields.read path table |> Result.map f);
  }

let table { keys; read } path value =
  let* fields = typed ~expected:"a table" Otoml.get_table path value in
  let is_known (key, _) = List.exists (String.equal key) keys in
  match List.find_opt (fun field -> not (is_known field)) fields with
  | Some (key, _) -> Error (Unknown_key (show (key :: path)))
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
  | Missing_key key -> Format.fprintf ppf "missing key `%s`" key
  | Unknown_key key -> Format.fprintf ppf "unknown key `%s`" key
  | Wrong_type { key; expected } ->
      Format.fprintf ppf "expected `%s` to be %s" key expected
  | Invalid_value { key; value; rule } ->
      Format.fprintf ppf {|invalid `%s`: `%s`
    = note: %s|} key value rule
