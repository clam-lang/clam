(* A case that runs this long is taken to loop forever. *)
let timeout = 15.

type arguments = {
  clamc : string;
  clam : string;
  command : Command.t;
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
  | Parse -> (clamc, [ "-fparse-only" ])
  | Resolve -> (clamc, [ "-fresolve-only" ])
  | Check -> (clamc, [ "-fsyntax-only"; "-fverify-intermediate-code" ])
  | Lower -> (clamc, [ "--emit-core"; "-fverify-intermediate-code" ])
  | Compile -> (clamc, [ "-fverify-intermediate-code" ])
  | Run ->
      ( clam,
        [ "run"; "-fverify-intermediate-code"; "-j1"; "--build-dir"; build_dir ]
      )

(* Whether the case stops before there is any C. Then it is also compiled, only
   to see that the compiler does not crash on it. *)
let stops_early : Command.t -> bool = function
  | Parse | Resolve | Check -> true
  | Lower | Compile | Run -> false

let is_hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

(* A part of a name, between two `_`. *)
let is_hash part = String.length part = 8 && String.for_all is_hex part

module Hashes = Map.Make (String)

(* A name has the hash of its module's path, which says nothing to a reader and
   is left out. If it is of a type in a functor, a second hash is for the
   arguments. That is replaced by a letter, another one for each:

     clam_main_fad58de7_f                       clam_main_f
     clam_coll_36d72e22_4cell_16980910_Cell     clam_coll_4cell_A_Cell
     clam_coll_36d72e22_4cell_0ed7101a_Cell     clam_coll_4cell_B_Cell *)
let without_hashes c =
  let is_in_name = function
    | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' -> true
    | _ -> false
  in
  let letter_of hash letters =
    match Hashes.find_opt hash letters with
    | Some letter -> (letter, letters)
    | None ->
        let letter =
          Char.chr (Char.code 'A' + Hashes.cardinal letters) |> String.make 1
        in
        (letter, Hashes.add hash letter letters)
  in
  let add (parts, in_functor, letters) part =
    if is_hash part && in_functor then
      let letter, letters = letter_of part letters in
      (letter :: parts, in_functor, letters)
    else if is_hash part then (parts, true, letters)
    else (part :: parts, in_functor && String.for_all is_in_name part, letters)
  in
  let parts, _, _ =
    String.split_on_char '_' c |> List.fold_left add ([], false, Hashes.empty)
  in
  List.rev parts |> String.concat "_"

(* The C as it is compared: without the hashes, and with the paths of headers relative to the module's directory, so that it is the same in every
   checkout. *)
let portable ~directory c =
  String.replace_all ~sub:(directory ^ "/") ~by:"" c |> without_hashes

let make_portable ~directory path =
  let c = In_channel.with_open_bin path In_channel.input_all in
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel (portable ~directory c))

(* What is wrong with the C files that `clam` leaves in [build_dir], if they do not
   agree. There are none if the program has an error. *)
let c_disagreements build_dir =
  if Sys.file_exists build_dir then
    Sys.readdir build_dir |> Array.to_list
    |> List.filter (fun name -> Filename.check_suffix name ".c")
    |> List.map (fun name ->
        In_channel.with_open_bin
          (Filename.concat build_dir name)
          In_channel.input_all)
    |> C_agreement.disagreements
  else []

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
        { clamc; clam; command = Command.of_string command; file; id; keep }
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
      | WEXITED 2 when command <> Run -> None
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
      invocation { arguments with command = Compile } ~build_dir
    in
    record_failure
      (run_command ~stdout:nowhere ~stderr:nowhere (absolute program)
         (arguments_of args));
    Unix.close nowhere);
  c_disagreements build_dir
  |> List.iter (fun definition ->
      let line =
        without_hashes definition
        |> Format.asprintf "a struct differs in two C files: %s\n"
      in
      ignore (Unix.write_substring e line 0 (String.length line)));
  remove_directory build_dir;
  Unix.close stdin;
  Sys.chdir cwd;
  Unix.close o;
  Unix.close e;
  if command = Compile then make_portable ~directory stdout_file;
  let keep = String.Set.of_list keep in
  outputs
  |> List.iter (fun (ext, f) ->
      if (Unix.stat f).st_size = 0 && not (String.Set.mem ext keep) then
        Sys.remove f)
