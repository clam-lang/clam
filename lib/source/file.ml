type t = Path of string | Built_in of string

let of_path p = Path p
let built_in n = Built_in n
let name = function Path p | Built_in p -> p
let is_built_in = function Path _ -> false | Built_in _ -> true
let equal a b = a = b
let compare = Stdlib.compare
