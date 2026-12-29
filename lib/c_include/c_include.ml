type t = { directory : Path.t; names : string list; defines : string list }

module Map = Map.Make (struct
  type nonrec t = t

  let compare = Stdlib.compare
end)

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
  name : string;
  params : string list;
  meaning : meaning;
}

and meaning =
  | One_in_program
  | Static_at of place
  | Expands_to of { text : string; uses : (string * place) list }

and place = { file : Path.t; offset : int }

(* The file is not in the directory that the names are relative to. *)
let include_from ~root directory name =
  let path = Path.(join root directory / name |> to_string) in
  if is_bracketed name then include_line name
  else
    Format.asprintf {|#if __has_include("%s")
%s#else
%s#endif
|} path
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

let equal a b =
  Path.equal a.directory b.directory
  && List.equal String.equal a.names b.names
  && List.equal String.equal a.defines b.defines

let imports entities =
  List.fold ~init:[]
    (fun found { headers; _ } ->
      if List.exists (equal headers) found then found else headers :: found)
    entities
  |> List.rev

let dialect = [ "-std=c23"; "-D_DEFAULT_SOURCE" ]
