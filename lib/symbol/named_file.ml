type t = Module of Module_id.t | Header of Header_id.t

let file = function
  | Module module_id -> Module_id.file module_id
  | Header header -> Some (Header_id.file header)

let in_brackets = Format.asprintf "<%s>"

let name = function
  | Module module_id -> Module_id.name module_id
  | Header header ->
      Header_id.path header |> Path.file_name
      |> Option.fold ~none:"" ~some:in_brackets

let text = function
  | Module module_id -> Module_id.text module_id
  | Header header -> Header_id.path header |> Path.to_string |> in_brackets

(* The innermost directory that has all of [files] in it, from [directory] up. *)
let rec common_directory files directory =
  let has file = Option.is_some (Path.strip_prefix ~prefix:directory file) in
  match Path.parent directory with
  | Some above when not (Path.Set.for_all has files) ->
      common_directory files above
  | Some _ | None -> directory

let from_common_directory files =
  let directory = common_directory files (Path.Set.min_elt files) in
  fun file ->
    Path.strip_prefix ~prefix:directory file |> Option.value ~default:file

let distinguishing_names named =
  let add files_of t =
    match file t with
    | None -> files_of
    | Some file ->
        String.Map.update (name t)
          (fun files ->
            Option.value files ~default:Path.Set.empty
            |> Path.Set.add file |> Option.some)
          files_of
  in
  let shortened =
    List.fold ~init:String.Map.empty add named
    |> String.Map.filter (fun _ files -> Path.Set.cardinal files > 1)
    |> String.Map.map from_common_directory
  in
  fun t ->
    match (file t, String.Map.find_opt (name t) shortened) with
    | Some file, Some shortened -> (
        let path = Path.to_string (shortened file) in
        match t with Module _ -> path | Header _ -> in_brackets path)
    | (Some _ | None), _ -> name t
