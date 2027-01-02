type configuration = {
  include_paths : Path.t list;
  system_paths : Path.t list;
  defines : string list;
}

(* An error for people, as `tools.h:2: "UNIT is already defined"`. One in the
   file at [path], which we made up, has no place that means something to
   them. *)
let describe path ({ message; place } : Clang.error) =
  match place.file with
  | Some file when not (Path.equal file path) ->
      Format.asprintf "%a:%d: %s" Path.pp file place.line message
  | Some _ | None -> message

let with_unit ?others { include_paths; system_paths; defines = _ } ~macros
    ~warnings ~path text (read : 'unit. 'unit Clang.unit_ -> 'a) =
  let each flag =
    List.concat_map (fun directory -> [ flag; Path.to_string directory ])
  in
  let args =
    C_include.dialect
    @ [ "-xc"; "-nostdinc"; "-ferror-limit=0" ]
    @ warnings @ each "-I" include_paths
    @ each "-isystem" system_paths
  in
  Clang.with_unit ?others ~macros ~args ~path text read
