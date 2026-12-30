type t = { path : Path.t; file : Path.t }

let make ~path ~file = { path; file }
let path { path; _ } = path
let file { file; _ } = file
let compare a b = Path.compare a.path b.path
