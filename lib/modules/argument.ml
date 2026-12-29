open Module_contents
module Module_id = Symbol.Module_id

let identity m : Symbol.Application.identity =
  match m.bodies with
  | Of_file when Module_id.equal m.id Module_id.c -> C_headers m.header_files
  | Of_file -> File m.id
  | Instance { instance; _ } -> Module instance
  | Written_in _ -> failwith "a module type that is not a module"

let name_of_header path =
  Path.file_name path |> Option.map (Format.asprintf "<%s>")

let name m =
  let inside =
    match m.bodies with
    | Instance { owner; _ } -> Symbol.Owner.path owner
    | Of_file | Written_in _ -> []
  in
  let file =
    match m.header_files with
    | [] -> Module_id.name m.id
    | headers -> List.filter_map name_of_header headers |> String.concat ", "
  in
  String.concat "::" (file :: inside)

let of_module m : Symbol.Application.argument =
  { identity = identity m; name = name m }
