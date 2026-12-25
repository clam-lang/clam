type headers = { directory : string; names : string list }

let is_bracketed = String.starts_with ~prefix:"<"

let include_line name =
  if is_bracketed name then Format.asprintf "#include %s\n" name
  else Format.asprintf "#include \"%s\"\n" name

let include_lines { names; directory = _ } =
  names |> List.map include_line |> String.concat ""

type t = { headers : headers; symbol : string; code : string }

let make headers ~name ~code =
  let digest =
    headers.directory :: include_lines headers :: [ code ~symbol:"" ]
    |> String.concat "\n" |> Digest.string |> Digest.to_hex
  in
  let symbol = Format.asprintf "c6_%s_%s" digest name in
  { headers; symbol; code = code ~symbol }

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

let source ~root { directory; names } wrappers =
  let includes = List.map (include_from ~root directory) names in
  let code =
    wrappers
    |> List.sort_uniq (fun a b -> String.compare a.symbol b.symbol)
    |> List.map (fun { code; _ } -> code)
  in
  String.concat "" (includes @ code)

let sources ~root wrappers =
  wrappers
  |> List.map (fun { headers; _ } -> headers)
  |> List.sort_uniq Stdlib.compare
  |> List.map (fun headers ->
      wrappers
      |> List.filter (fun wrapper -> wrapper.headers = headers)
      |> source ~root headers)
