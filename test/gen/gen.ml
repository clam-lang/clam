let nonempty path = Sys.file_exists path && (Unix.stat path).st_size > 0

(* [input] is the file given to c6c, [base] is the path the expected output
   has, without its extension, and [deps] are the other files the case reads.
*)
let rule ~id ~base ~input ~deps =
  let keep ext = if nonempty (base ^ ext) then " " ^ ext else "" in
  Printf.printf
    "(rule (alias runtest) (deps %%{bin:c6c}%s) (action (progn (run \
     %%{exe:../../gen/run_case.exe} %%{bin:c6c} %%{dep:../%s} %s%s%s) (diff? \
     ../%s.stdout %s.stdout.actual) (diff? ../%s.stderr %s.stderr.actual))))\n"
    deps input id (keep ".stdout") (keep ".stderr") base id base id

(* A case is [dir/name.c6], with [name.c6i] as its interface when that exists;
   [dir/name.c6i] alone; or a directory [dir/name/] holding [main.c6] and the
   files it uses. *)
let case dir f =
  let path = Filename.concat dir f in
  let name = Filename.remove_extension f in
  let base = Filename.concat dir name in
  if Filename.check_suffix f ".c6" then
    let interface = base ^ ".c6i" in
    let deps = if Sys.file_exists interface then " ../" ^ interface else "" in
    rule ~id:(dir ^ "." ^ name) ~base ~input:path ~deps
  else if Filename.check_suffix f ".c6i" then (
    if not (Sys.file_exists (base ^ ".c6")) then
      rule ~id:(dir ^ "." ^ name) ~base ~input:path ~deps:"")
  else if
    Sys.is_directory path && Sys.file_exists (Filename.concat path "main.c6")
  then
    let base = Filename.concat path "main" in
    let deps = Printf.sprintf " (glob_files_rec ../%s/*.{c6,c6i})" path in
    rule ~id:(dir ^ "." ^ f) ~base ~input:(base ^ ".c6") ~deps

let entries dir = Sys.readdir dir |> Array.to_list |> List.sort compare

(* Every source file under [tree] is a case that must print nothing. If one
   does, what it prints is expected in [examples/], next to the cases, so that
   nothing is written among the examples. *)
let rec example tree rel =
  let path = Filename.concat tree rel in
  if Sys.is_directory path then
    List.iter (fun f -> example tree (Filename.concat rel f)) (entries path)
  else if Filename.check_suffix rel ".c6" || Filename.check_suffix rel ".c6i"
  then
    let id = String.concat "." (String.split_on_char '/' rel) in
    rule ~id:("examples." ^ id)
      ~base:(Filename.concat "examples" id)
      ~input:path ~deps:""

(* [gen CASES... --examples TREE...] *)
let rec cases = function
  | "--examples" :: trees -> List.iter (fun tree -> example tree "") trees
  | dir :: rest ->
      List.iter (case dir) (entries dir);
      cases rest
  | [] -> ()

let () = cases (List.tl (Array.to_list Sys.argv))
