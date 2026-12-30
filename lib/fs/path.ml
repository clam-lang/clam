type t = string

let here = "."
let is_absolute = String.starts_with ~prefix:"/"

let components path =
  String.split_on_char '/' path
  |> List.filter (function "" | "." -> false | _ -> true)

let of_components ~absolute components =
  match (absolute, String.concat "/" components) with
  | true, names -> Format.asprintf "/%s" names
  | false, "" -> here
  | false, names -> names

let of_string text =
  of_components ~absolute:(is_absolute text) (components text)

let to_string path = path
let pp = Format.pp_print_string
let equal = String.equal
let compare = String.compare

module Map = String.Map
module Set = String.Set

let join directory path =
  if is_absolute path then path
  else
    of_components ~absolute:(is_absolute directory)
      (components directory @ components path)

let relative_to ~directory path =
  let rec from directory path =
    match (directory, path) with
    | outer :: directory, inner :: path when String.equal outer inner ->
        from directory path
    | above, rest -> List.map (Fun.const "..") above @ rest
  in
  let parts path =
    let parts = components path in
    if is_absolute path && not (List.exists (String.equal "..") parts) then
      parts
    else invalid_arg "Path.relative_to"
  in
  of_components ~absolute:false (from (parts directory) (parts path))

let ( / ) directory text = join directory (of_string text)

let parent path =
  match List.rev (components path) with
  | [] -> None
  | _ :: above ->
      Some (of_components ~absolute:(is_absolute path) (List.rev above))

let file_name path =
  match List.rev (components path) with
  | [] | ".." :: _ -> None
  | name :: _ -> Some name

(* The file name's stem and extension. *)
let split name =
  match String.rindex_opt name '.' with
  | None | Some 0 -> (name, None)
  | Some dot -> (String.take dot name, Some (String.drop (dot + 1) name))

let file_stem path =
  file_name path
  |> Option.map (fun name ->
      let stem, _ = split name in
      stem)

let extension path =
  file_name path
  |> Option.and_then (fun name ->
      let _, extension = split name in
      extension)

(* With another file name, made from the stem. *)
let renamed path ~f =
  match (parent path, file_stem path) with
  | Some directory, Some stem -> directory / f stem
  | None, _ | _, None -> path

let with_extension extension =
  renamed ~f:(fun stem -> Format.asprintf "%s.%s" stem extension)

let without_extension = renamed ~f:Fun.id

let strip_prefix ~prefix path =
  let rec strip prefix path =
    match (prefix, path) with
    | [], rest -> Some (of_components ~absolute:false rest)
    | outer :: prefix, inner :: path when String.equal outer inner ->
        strip prefix path
    | _ :: _, _ -> None
  in
  if Bool.equal (is_absolute prefix) (is_absolute path) then
    strip (components prefix) (components path)
  else None
