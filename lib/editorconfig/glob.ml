(** What a glob is matched against. *)
type scope =
  | File_name  (** the name of the file, for a glob with no [/], as `*.clm` *)
  | Relative_path
      (** the path from the directory of the `.editorconfig`, for a glob with a
          [/], as `lib/*.clm` *)

type t = { pattern : Dune_glob.V1.t; scope : scope }

let compile text =
  match Dune_glob.V1.of_string_result text with
  | Ok pattern -> pattern
  | Error _ -> Dune_glob.V1.empty

let of_section_name name =
  if String.contains name '/' then
    let text =
      if String.starts_with ~prefix:"/" name then String.drop 1 name else name
    in
    { pattern = compile text; scope = Relative_path }
  else { pattern = compile name; scope = File_name }

let matches { pattern; scope } path =
  match scope with
  | Relative_path -> Dune_glob.V1.test pattern (Path.to_string path)
  | File_name -> (
      match Path.file_name path with
      | Some name -> Dune_glob.V1.test pattern name
      | None -> false)
