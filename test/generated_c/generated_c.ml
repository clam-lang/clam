let empty : Core.t =
  {
    file = "";
    structs = Symbol.Body_id.Map.empty;
    imports = [];
    headers = [];
    variables = [];
    functions = [];
  }

(* The first line has the name of the file. *)
let after_first_line c = String.drop (String.index c '\n' + 1) c

let without_prelude c =
  let prelude =
    C_backend.emit ~root:"/" empty |> after_first_line |> String.trim
  in
  let c = after_first_line c in
  if String.starts_with ~prefix:prelude c then
    String.drop (String.length prelude) c
  else failwith "C that does not start as that of every module"

let is_hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

(* A part of a name, between two `_`. *)
let is_hash part = String.length part = 8 && String.for_all is_hex part

let without_hashes c =
  String.split_on_char '_' c
  |> List.filter (fun part -> not (is_hash part))
  |> String.concat "_"

let portable ~directory c =
  String.replace_all ~sub:(directory ^ "/") ~by:"" c |> without_hashes
