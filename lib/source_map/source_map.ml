module Lines = Map.Make (Int)

type t = Source.Span.t Lines.t

let empty = Lines.empty
let add ~line span map = Lines.add line span map
let find ~line map = Lines.find_opt line map
