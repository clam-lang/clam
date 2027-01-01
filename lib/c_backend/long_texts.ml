type text = { element : Integer.t; units : int iarray }

module Texts = Map.Make (struct
  type t = text

  let compare = Stdlib.compare
end)

type t = int Texts.t

let empty = Texts.empty

(* C23 5.2.5.2. *)
let longest_in_c = 4095

let add text texts =
  if Iarray.length text.units > longest_in_c && not (Texts.mem text texts) then
    Texts.add text (Texts.cardinal texts + 1) texts
  else texts

let in_core ({ variables; functions; _ } : Core.t) =
  let found = ref empty in
  let constant : Core.constant -> Core.constant = function
    | Text { element; units } as text ->
        found := add { element; units } !found;
        text
    | ( Integer_value _ | Floating_value _ | Bool_value _ | Null _ | Function _
      | Zero _ | Align_of _ ) as constant ->
        constant
  in
  let mapper : Core_map.mapper =
    {
      abstract = (fun symbol -> Core_type.unqualified (Abstract symbol));
      body = Fun.id;
      global = Fun.id;
      constant;
    }
  in
  List.iter (fun v -> ignore (Core_map.variable mapper v)) variables;
  List.iter (fun f -> ignore (Core_map.fn mapper f)) functions;
  !found

let name_of_number = Format.asprintf "clam_text_%d"

let name text texts =
  if Texts.is_empty texts then None
  else Texts.find_opt text texts |> Option.map name_of_number

let bindings texts =
  Texts.bindings texts
  |> List.sort (fun (_, a) (_, b) -> Int.compare a b)
  |> List.map (fun (text, number) -> (name_of_number number, text))
