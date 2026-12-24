type t = string

let of_path path = path
let path id = id
let name = Filename.basename
let equal = String.equal
let compare = String.compare
