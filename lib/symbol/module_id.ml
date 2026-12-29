type t = File of Path.t | Built_in of string

let of_path path = File path
let built_in name = Built_in name
let c = built_in "<C>"

let text = function
  | File path -> Path.to_string path
  | Built_in name -> "/" ^ name

let name = function
  | File path -> Path.file_name path |> Option.value ~default:""
  | Built_in name -> name

let compare a b =
  match (a, b) with
  | File a, File b -> Path.compare a b
  | Built_in a, Built_in b -> String.compare a b
  | File _, Built_in _ -> -1
  | Built_in _, File _ -> 1

let equal a b = compare a b = 0
