type t = Global of Identity.place list | Local of int

let compare_places (a : Identity.place) (b : Identity.place) =
  match Path.compare a.path b.path with
  | 0 -> Source.Offset.compare a.start b.start
  | order -> order

let compare a b =
  match (a, b) with
  | Global a, Global b -> List.compare compare_places a b
  | Local a, Local b -> Int.compare a b
  | Global _, Local _ -> -1
  | Local _, Global _ -> 1
