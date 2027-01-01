type t =
  | File of {
      path : Path.t;  (** from the root of the project *)
      file : Path.t;
    }
  | Built_in of string

let of_file ~project_root file =
  File { path = Path.relative_to ~directory:project_root file; file }

let file = function File { file; _ } -> Some file | Built_in _ -> None
let built_in name = Built_in name
let c = built_in "<C>"

let text = function
  | File { path; _ } -> Path.to_string path
  | Built_in name -> "/" ^ name

let name = function
  | File { path; _ } -> Path.file_name path |> Option.value ~default:""
  | Built_in name -> name

let path_from t ~includer =
  let directory = Option.bind (file includer) Path.parent in
  match (file t, directory) with
  | Some file, Some directory -> Path.relative_to ~directory file
  | None, _ | _, None -> failwith "the path between modules without files"

let compare a b =
  match (a, b) with
  | File { path = a; _ }, File { path = b; _ } -> Path.compare a b
  | Built_in a, Built_in b -> String.compare a b
  | File _, Built_in _ -> -1
  | Built_in _, File _ -> 1

let equal a b = compare a b = 0

module Set = Set.Make (struct
  type nonrec t = t

  let compare = compare
end)

module Map = Map.Make (struct
  type nonrec t = t

  let compare = compare
end)
