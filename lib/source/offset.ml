type t = int

let of_int byte = byte
let to_int offset = offset
let start_of_file = 0
let end_of_text text = String.length text
let equal = Int.equal
let compare = Int.compare
let min = Int.min
let max = Int.max
let add offset bytes = offset + bytes
let length ~from ~until = until - from
let pp ppf offset = Format.pp_print_int ppf offset

module Map = Map.Make (Int)
