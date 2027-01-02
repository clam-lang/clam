(* Whether the case expects something here. An empty file would say the same as none,
   so it is an error. *)
let is_expected path =
  Sys.file_exists path
  && ((Unix.stat path).st_size > 0
     || failwith (path ^ " is empty: remove it, or the case expects nothing"))

(* Changes with the `clang` on the `PATH`, which `clamc` asks where the headers of C
   are. The rules are included in `test/cases/check`. *)
let clang_in_use = " ../../clang_in_use/clang.txt"

(* [input] is the file given to clamc or clam, [base] is the path the expected output
   has, without its extension, and [deps] are the other files the case reads.
   What a compiled case writes to stdout is C or Core, and is expected in a `.c`
   or a `.clmcore`. *)
let rule ~command ~id ~base ~input ~deps =
  let stdout =
    match (command : Command.t) with
    | Compile -> ".c"
    | Lower -> ".clmcore"
    | Parse | Resolve | Check | Run -> ".stdout"
  in
  (* What `clam run` builds is compiled with `CFLAGS`. *)
  let compiles : string =
    match (command : Command.t) with
    | Run -> " (env_var CFLAGS)"
    | Parse | Resolve | Check | Lower | Compile -> ""
  in
  let pp_keep ppf (expected, ext) =
    if is_expected (Format.asprintf "%s%s" base expected) then
      Format.fprintf ppf " %s" ext
  in
  Format.printf
    "(rule (alias runtest) (deps %%{bin:clamc} %%{bin:clam}%s%s%s) (action \
     (progn (run %%{exe:../../gen/run_case.exe} %%{bin:clamc} %%{bin:clam} %s \
     %%{dep:../%s} %s%a%a) (diff? ../%s%s %s.stdout.actual) (diff? \
     ../%s.stderr %s.stderr.actual))))\n"
    clang_in_use compiles deps
    (Command.to_string command)
    input id pp_keep (stdout, ".stdout") pp_keep (".stderr", ".stderr") base
    stdout id base id

(* [input] is a C program, which must print the same as the case. *)
let rule_as_c ~id ~base ~input =
  Format.printf
    "(rule (alias runtest) (deps%s (env_var CFLAGS)) (action (progn \
     (with-stdout-to %s.as_c.actual (system \"clang -x c -std=c23 -w \
     -ffp-contract=off $CFLAGS -o %s.as_c %%{dep:../%s} && ./%s.as_c\")) (diff \
     ../%s.stdout %s.as_c.actual))))\n"
    clang_in_use id id input id base id

(* What a case's files have in common, without an extension. *)
let base dir f =
  let path = Filename.concat dir f in
  if Sys.file_exists path && Sys.is_directory path then
    Filename.concat path "main"
  else Filename.remove_extension path

(* A case is [dir/name.clm], with [name.clmi] as its interface when that exists;
   [dir/name.clmi] alone; or a directory [dir/name/] holding [main.clm] and the
   files it uses. In `same-as-c`, the file is a C program too, and a directory has
   that in [main.c]. *)
let case ~command dir f =
  let rule = rule ~command in
  let path = Filename.concat dir f in
  let name = Filename.remove_extension f in
  let base = Filename.concat dir name in
  let id name =
    Format.asprintf "%s.%s.%s" dir name (Command.to_string command)
  in
  if Filename.check_suffix f ".clm" then (
    let interface = Format.asprintf "%s.clmi" base in
    let deps =
      if Sys.file_exists interface then Format.asprintf " ../%s" interface
      else ""
    in
    rule ~id:(id name) ~base ~input:path ~deps;
    if dir = "same-as-c" then rule_as_c ~id:(id name) ~base ~input:path)
  else if Filename.check_suffix f ".clmi" then (
    if not (Sys.file_exists (Format.asprintf "%s.clm" base)) then
      rule ~id:(id name) ~base ~input:path ~deps:"")
  else if
    Sys.is_directory path && Sys.file_exists (Filename.concat path "main.clm")
  then (
    let base = Filename.concat path "main" in
    let deps =
      Format.asprintf " (glob_files_rec ../%s/*.{clm,clmi,h,flags})" path
    in
    rule ~id:(id f) ~base ~input:(Format.asprintf "%s.clm" base) ~deps;
    if dir = "same-as-c" then
      rule_as_c ~id:(id f) ~base ~input:(Format.asprintf "%s.c" base))

let entries dir = Sys.readdir dir |> Array.to_list |> List.sort String.compare

(* Every source file under [tree] is a case that must print nothing. If one
   does, what it prints is expected in [examples/], next to the cases, so that
   nothing is written among the examples. *)
let rec example tree rel =
  let path = Filename.concat tree rel in
  if Sys.is_directory path then
    entries path |> List.iter (fun f -> example tree (Filename.concat rel f))
  else if Filename.check_suffix rel ".clm" || Filename.check_suffix rel ".clmi"
  then
    let id = rel |> String.split_on_char '/' |> String.concat "." in
    rule ~command:Parse
      ~id:(Format.asprintf "examples.%s" id)
      ~base:(Filename.concat "examples" id)
      ~input:path ~deps:""

(* Whether a case runs on this machine. If it has a `.only` file, each line of
   that is a system it runs on, or a system and an architecture. *)
let runs_on ~system ~architecture base =
  let only = Format.asprintf "%s.only" base in
  let is_host line =
    line = system || line = Format.asprintf "%s %s" system architecture
  in
  (not (Sys.file_exists only))
  || In_channel.with_open_text only In_channel.input_all
     |> String.split_on_char '\n' |> List.exists is_host

(* What a category's cases do with a file. *)
let commands : string -> Command.t list = function
  | "syntax" | "c-testsuite" -> [ Parse ]
  | "resolve" -> [ Resolve ]
  | "types" -> [ Check ]
  | "codegen" -> [ Lower; Compile ]
  | "run" | "same-as-c" -> [ Run ]
  | category -> failwith (Format.asprintf "unknown category `%s`" category)

(* [gen SYSTEM ARCHITECTURE CASES... --examples TREE...] *)
let rec cases ~runs = function
  | "--examples" :: trees -> List.iter (fun tree -> example tree "") trees
  | dir :: rest ->
      let commands = commands dir in
      entries dir
      |> List.filter (fun f -> runs (base dir f))
      |> List.iter (fun f ->
          commands |> List.iter (fun command -> case ~command dir f));
      cases ~runs rest
  | [] -> ()

let () =
  match Sys.args with
  | system :: architecture :: rest ->
      cases ~runs:(runs_on ~system ~architecture) rest
  | _ -> failwith "gen SYSTEM ARCHITECTURE CASES... --examples TREE..."
