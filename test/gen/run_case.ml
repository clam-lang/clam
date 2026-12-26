(* A case that runs this long is taken to loop forever. *)
let timeout = 15.

type arguments = {
  clamc : string;
  clam : string;
  command : string;
  file : string;
  id : string;
  keep : string list;
}

(* The options in [main.flags], one on each line, if the case has it. *)
let flags file =
  let path = Format.asprintf "%s.flags" (Filename.remove_extension file) in
  if Sys.file_exists path then
    In_channel.with_open_text path In_channel.input_all
    |> String.split_on_char '\n'
    |> List.filter (fun line -> not (String.equal line ""))
  else []

(* The program that a case runs, and its arguments before the file. A program is
   built with one job, so that the order of its errors is always the same. *)
let invocation { clamc; clam; command; _ } ~build_dir =
  match command with
  | "parse" -> (clamc, [ "-fparse-only" ])
  | "resolve" -> (clamc, [ "-fresolve-only" ])
  | "check" -> (clamc, [ "-fsyntax-only"; "-fverify-intermediate-code" ])
  | "lower" -> (clamc, [ "--emit-core"; "-fverify-intermediate-code" ])
  | "compile" -> (clamc, [ "-fverify-intermediate-code" ])
  | "run" ->
      ( clam,
        [ "run"; "-fverify-intermediate-code"; "-j1"; "--build-dir"; build_dir ]
      )
  | _ ->
      invalid_arg
        "run_case: COMMAND is parse, resolve, check, lower, compile or run"

(* Whether the case stops before there is any C. Then it is also compiled, only
   to see that the compiler does not crash on it. *)
let stops_early = function "parse" | "resolve" | "check" -> true | _ -> false
let is_hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

(* A part of a name, between two `_`. *)
let is_hash part = String.length part = 8 && String.for_all is_hex part

(* The C is made the same in every checkout: without the hash of a module's path
   that each name has, as in `clam_main_f`, and with the paths of headers
   relative to the module's directory. *)
let portable ~directory c =
  String.replace_all ~sub:(directory ^ "/") ~by:"" c
  |> String.split_on_char '_'
  |> List.filter (fun part -> not (is_hash part))
  |> String.concat "_"

let make_portable ~directory path =
  let c = In_channel.with_open_bin path In_channel.input_all in
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel (portable ~directory c))

let remove_directory directory =
  if Sys.file_exists directory then (
    Sys.readdir directory
    |> Array.iter (fun name -> Sys.remove (Filename.concat directory name));
    Sys.rmdir directory)

(* [run_case CLAMC CLAM COMMAND FILE ID KEEP...] runs COMMAND on FILE from its directory
   and leaves its output in [ID.stdout.actual] and [ID.stderr.actual]. An
   empty output file is removed unless its extension is in KEEP, so that a
   case with no expected file passes only when there is no output. *)
let () =
  let ({ command; file; id; keep; _ } as arguments) =
    match Sys.args with
    | clamc :: clam :: command :: file :: id :: keep ->
        { clamc; clam; command; file; id; keep }
    | _ -> invalid_arg "run_case: CLAMC CLAM COMMAND FILE ID KEEP..."
  in
  let stdout_file = Format.asprintf "%s.stdout.actual" id
  and stderr_file = Format.asprintf "%s.stderr.actual" id in
  let outputs = [ (".stdout", stdout_file); (".stderr", stderr_file) ] in
  let fd f = Unix.openfile f [ O_WRONLY; O_CREAT; O_TRUNC ] 0o644 in
  let o = fd stdout_file and e = fd stderr_file in
  let cwd = Sys.getcwd () in
  let absolute path =
    if Filename.is_relative path then Filename.concat cwd path else path
  in
  let build_dir = absolute (Format.asprintf "%s.build" id) in
  let program, args = invocation arguments ~build_dir in
  let program = absolute program in
  Sys.chdir (Filename.dirname file);
  let directory = Sys.getcwd () in
  let stdin = Unix.openfile "/dev/null" [ O_RDONLY ] 0 in
  let run_command ~stdout ~stderr prog args =
    let pid =
      match Unix.fork () with
      | 0 ->
          ignore (Unix.setsid ());
          Unix.dup2 stdin Unix.stdin;
          Unix.dup2 stdout Unix.stdout;
          Unix.dup2 stderr Unix.stderr;
          Unix.execvp prog (Array.of_list (prog :: args))
      | pid -> pid
    in
    let deadline = Unix.gettimeofday () +. timeout in
    let rec wait () =
      match Unix.waitpid [ WNOHANG ] pid with
      | 0, _ when Unix.gettimeofday () > deadline ->
          Unix.kill (-pid) Sys.sigkill;
          ignore (Unix.waitpid [] pid);
          let msg = Format.asprintf "timed out after %.0f seconds\n" timeout in
          ignore (Unix.write_substring e msg 0 (String.length msg));
          Format.eprintf "%s: %s%!" file msg;
          exit 1
      | 0, _ ->
          Unix.sleepf 0.01;
          wait ()
      | _, status -> status
    in
    wait ()
  in
  (* clamc and clam exit 2 when the file has an error, and its diagnostics say so. Any
     other failure ends stderr with the exit status, so it can't pass for a
     success. `clam run` can also exit 2 because the program did. *)
  let record_failure status =
    let line =
      match status with
      | Unix.WEXITED 0 -> None
      | WEXITED 2 when not (String.equal command "run") -> None
      | WEXITED code -> Some (Format.asprintf "exit status %d\n" code)
      | WSIGNALED _ | WSTOPPED _ -> Some "killed by a signal\n"
    in
    line
    |> Option.iter (fun msg ->
        ignore (Unix.write_substring e msg 0 (String.length msg)))
  in
  let file = Filename.basename file in
  let arguments_of args = args @ flags file @ [ file ] in
  record_failure (run_command ~stdout:o ~stderr:e program (arguments_of args));
  if stops_early command then (
    let nowhere = Unix.openfile "/dev/null" [ O_WRONLY ] 0 in
    let program, args =
      invocation { arguments with command = "compile" } ~build_dir
    in
    record_failure
      (run_command ~stdout:nowhere ~stderr:nowhere (absolute program)
         (arguments_of args));
    Unix.close nowhere);
  remove_directory build_dir;
  Unix.close stdin;
  Sys.chdir cwd;
  Unix.close o;
  Unix.close e;
  if String.equal command "compile" then make_portable ~directory stdout_file;
  outputs
  |> List.iter (fun (ext, f) ->
      if (Unix.stat f).st_size = 0 && not (List.exists (String.equal ext) keep)
      then Sys.remove f)
