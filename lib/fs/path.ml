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

let join directory path =
  if is_absolute path then path
  else
    of_components ~absolute:(is_absolute directory)
      (components directory @ components path)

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

let file_stem path =
  file_name path
  |> Option.map (fun name ->
      match String.rindex_opt name '.' with
      | None | Some 0 -> name
      | Some dot -> String.take dot name)
