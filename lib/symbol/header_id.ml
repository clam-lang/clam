type found = From_directory | At_fixed_place
type t = { file : Path.t; path : Path.t }

let make ~project_root ~found file =
  let is_in_project =
    Option.is_some (Path.strip_prefix ~prefix:project_root file)
  in
  let path =
    match found with
    | At_fixed_place when not is_in_project -> file
    | At_fixed_place | From_directory ->
        Path.relative_to ~directory:project_root file
  in
  { file; path }

let file { file; _ } = file
let text { path; _ } = Path.to_string path
let compare a b = Path.compare a.file b.file
