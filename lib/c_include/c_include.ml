type t = { directory : string; names : string list; defines : string list }

let is_bracketed = String.starts_with ~prefix:"<"

let include_line name =
  if is_bracketed name then Format.asprintf "#include %s\n" name
  else Format.asprintf "#include \"%s\"\n" name

(* As in C, one with no value is 1. *)
let define_line define =
  match String.index_opt define '=' with
  | None -> Format.asprintf "#define %s 1\n" define
  | Some at ->
      let value = String.sub define (at + 1) (String.length define - at - 1) in
      Format.asprintf "#define %s %s\n" (String.sub define 0 at) value

let include_lines { names; defines; directory = _ } =
  List.map define_line defines @ List.map include_line names |> String.concat ""

type entity = {
  headers : t;
  text : string;
  params : string list;
  place : place option;
}

and place = { file : string; offset : int }

(* The file is not in the directory that the names are relative to. *)
let include_from ~root directory name =
  let path =
    if Filename.is_relative directory then
      Filename.concat (Filename.concat root directory) name
    else Filename.concat directory name
  in
  if is_bracketed name then include_line name
  else
    Format.asprintf "#if __has_include(\"%s\")\n%s#else\n%s#endif\n" path
      (include_line path) (include_line name)

(* The macros are the same for every import of a program. *)
let include_all ~root = function
  | [] -> ""
  | { defines; _ } :: _ as imports ->
      List.map define_line defines
      @ List.concat_map
          (fun { directory; names; defines = _ } ->
            List.map (include_from ~root directory) names)
          imports
      |> String.concat ""

let imports entities =
  List.fold ~init:[]
    (fun found { headers; _ } ->
      if List.mem headers found then found else headers :: found)
    entities
  |> List.rev

let dialect = [ "-std=c23"; "-D_DEFAULT_SOURCE" ]
