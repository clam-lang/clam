type t = { name : string; nanoseconds : float; allocated_words : float }

let to_yojson measured =
  `List
    (List.map
       (fun { name; nanoseconds; allocated_words } ->
         `Assoc
           [
             ("name", `String name);
             ("nanoseconds", `Float nanoseconds);
             ("allocated_words", `Float allocated_words);
           ])
       measured)

let to_json measured = Yojson.Safe.pretty_to_string (to_yojson measured)

let of_json text =
  let open Yojson.Safe.Util in
  let one json =
    {
      name = json |> member "name" |> to_string;
      nanoseconds = json |> member "nanoseconds" |> to_float;
      allocated_words = json |> member "allocated_words" |> to_float;
    }
  in
  match Yojson.Safe.from_string text |> convert_each one with
  | measured -> Ok measured
  | exception (Yojson.Json_error message | Type_error (message, _)) ->
      Error message
