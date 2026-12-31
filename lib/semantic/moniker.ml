type place = { path : Path.t; start : Source.Offset.t }
type t = Global of place list | Local of int

let compare_places a b =
  match Path.compare a.path b.path with
  | 0 -> Source.Offset.compare a.start b.start
  | order -> order

let compare a b =
  match (a, b) with
  | Global a, Global b -> List.compare compare_places a b
  | Local a, Local b -> Int.compare a b
  | Global _, Local _ -> -1
  | Local _, Global _ -> 1

let place_to_string { path; start } =
  Format.asprintf "%a:%d" Path.pp path (Source.Offset.to_int start)

let to_string = function
  | Global places -> String.concat "," (List.map place_to_string places)
  | Local number -> Format.asprintf "local %d" number
