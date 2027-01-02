type t = { directory : Path.t; names : string list; defines : string list }

module Key = struct
  type nonrec t = t

  let compare = Stdlib.compare
end

module Map = Map.Make (Key)
module Set = Set.Make (Key)

let is_bracketed = String.starts_with ~prefix:"<"

let make ~directory ~defines names =
  let directory =
    if List.for_all is_bracketed names then Path.here else directory
  in
  { directory; names; defines }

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

type static = Static_variable of string | Static_function of string
type use = Value of string | Type of string
type enum = { written : string; integer : Integer.t }

type entity = {
  headers : t;
  use : use;
  static : static option;
  only_called : string option;
  call_warning : string option;
  enums : enum list;
}

type layout = { size : int; alignment : int; offsets : int list }
type struct_ = { written : string option; members : string option list }
type place = { file : Path.t; offset : Source.Offset.t }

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

let describe { directory; names; defines = _ } =
  let describe name =
    if String.starts_with ~prefix:"<" name then Format.asprintf "`%s`" name
    else
      Path.join directory (Path.of_string name)
      |> Path.to_string |> Format.asprintf "`%s`"
  in
  List.map describe names |> String.concat ", "

let has_tag written =
  String.starts_with ~prefix:"struct " written
  || String.starts_with ~prefix:"union " written

let equal_layout a b =
  Int.equal a.size b.size
  && Int.equal a.alignment b.alignment
  && List.equal Int.equal a.offsets b.offsets

let equal a b =
  Path.equal a.directory b.directory
  && List.equal String.equal a.names b.names
  && List.equal String.equal a.defines b.defines

let imports entities =
  let add (found, seen) { headers; _ } =
    if Set.mem headers seen then (found, seen)
    else (headers :: found, Set.add headers seen)
  in
  let found, _ = List.fold ~init:([], Set.empty) add entities in
  List.rev found

let dialect = [ "-std=c23"; "-D_DEFAULT_SOURCE" ]
