module Lines = Map.Make (Int)

type place = { file : Path.t; span : Source.Span.t }
type t = place Lines.t

let empty = Lines.empty
let add ~line place map = Lines.add line place map
let find ~line map = Lines.find_opt line map
