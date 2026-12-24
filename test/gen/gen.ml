let nonempty path = Sys.file_exists path && (Unix.stat path).st_size > 0

(* [input] is the file given to c6c, [base] is that file without its
   extension, which the expected output sits next to, and [deps] are the other
   files the case reads. *)
let rule dir name ~base ~input ~deps =
  let id = dir ^ "." ^ name in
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
    rule dir name ~base ~input:path ~deps
  else if Filename.check_suffix f ".c6i" then (
    if not (Sys.file_exists (base ^ ".c6")) then
      rule dir name ~base ~input:path ~deps:"")
  else if
    Sys.is_directory path && Sys.file_exists (Filename.concat path "main.c6")
  then
    let base = Filename.concat path "main" in
    let deps = Printf.sprintf " (glob_files_rec ../%s/*.{c6,c6i})" path in
    rule dir f ~base ~input:(base ^ ".c6") ~deps

let () =
  Array.iteri
    (fun i dir ->
      if i > 0 then
        Sys.readdir dir |> Array.to_list |> List.sort compare
        |> List.iter (case dir))
    Sys.argv
