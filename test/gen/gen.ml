let nonempty path = Sys.file_exists path && (Unix.stat path).st_size > 0

(* [input] is the file given to c6c, [base] is the path the expected output
   has, without its extension, and [deps] are the other files the case reads.
*)
let rule ~command ~id ~base ~input ~deps =
  let pp_keep ppf ext =
    if nonempty (Format.asprintf "%s%s" base ext) then
      Format.fprintf ppf " %s" ext
  in
  Format.printf
    "(rule (alias runtest) (deps %%{bin:c6c}%s) (action (progn (run \
     %%{exe:../../gen/run_case.exe} %%{bin:c6c} %s %%{dep:../%s} %s%a%a) \
     (diff? ../%s.stdout %s.stdout.actual) (diff? ../%s.stderr \
     %s.stderr.actual))))\n"
    deps command input id pp_keep ".stdout" pp_keep ".stderr" base id base id

(* A case is [dir/name.c6], with [name.c6i] as its interface when that exists;
   [dir/name.c6i] alone; or a directory [dir/name/] holding [main.c6] and the
   files it uses. *)
let case ~command dir f =
  let rule = rule ~command in
  let path = Filename.concat dir f in
  let name = Filename.remove_extension f in
  let base = Filename.concat dir name in
  let id name = Format.asprintf "%s.%s" dir name in
  if Filename.check_suffix f ".c6" then
    let interface = Format.asprintf "%s.c6i" base in
    let deps =
      if Sys.file_exists interface then Format.asprintf " ../%s" interface
      else ""
    in
    rule ~id:(id name) ~base ~input:path ~deps
  else if Filename.check_suffix f ".c6i" then (
    if not (Sys.file_exists (Format.asprintf "%s.c6" base)) then
      rule ~id:(id name) ~base ~input:path ~deps:"")
  else if
    Sys.is_directory path && Sys.file_exists (Filename.concat path "main.c6")
  then
    let base = Filename.concat path "main" in
    let deps =
      Format.asprintf " (glob_files_rec ../%s/*.{c6,c6i,h,flags})" path
    in
    rule ~id:(id f) ~base ~input:(Format.asprintf "%s.c6" base) ~deps

let entries dir = Sys.readdir dir |> Array.to_list |> List.sort String.compare

(* Every source file under [tree] is a case that must print nothing. If one
   does, what it prints is expected in [examples/], next to the cases, so that
   nothing is written among the examples. *)
let rec example tree rel =
  let path = Filename.concat tree rel in
  if Sys.is_directory path then
    entries path |> List.iter (fun f -> example tree (Filename.concat rel f))
  else if Filename.check_suffix rel ".c6" || Filename.check_suffix rel ".c6i"
  then
    let id = rel |> String.split_on_char '/' |> String.concat "." in
    rule ~command:"parse"
      ~id:(Format.asprintf "examples.%s" id)
      ~base:(Filename.concat "examples" id)
      ~input:path ~deps:""

(* The c6c command that a category's cases run. *)
let command = function
  | "resolve" -> "resolve"
  | "types" -> "check"
  | "run" -> "run"
  | _ -> "parse"

(* [gen CASES... --examples TREE...] *)
let rec cases = function
  | "--examples" :: trees -> List.iter (fun tree -> example tree "") trees
  | dir :: rest ->
      List.iter (case ~command:(command dir) dir) (entries dir);
      cases rest
  | [] -> ()

let () = cases Sys.args
