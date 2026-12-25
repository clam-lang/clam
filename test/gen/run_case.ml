(* A case that runs this long is taken to loop forever. *)
let timeout = 15.

type arguments = {
  c6c : string;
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

(* [run_case C6C COMMAND FILE ID KEEP...] runs [C6C COMMAND FILE] from FILE's directory
   and leaves its output in [ID.stdout.actual] and [ID.stderr.actual]. An
   empty output file is removed unless its extension is in KEEP, so that a
   case with no expected file passes only when there is no output. *)
let () =
  let { c6c; command; file; id; keep } =
    match Sys.args with
    | c6c :: command :: file :: id :: keep -> { c6c; command; file; id; keep }
    | _ -> invalid_arg "run_case: C6C COMMAND FILE ID KEEP..."
  in
  let stdout_file = Format.asprintf "%s.stdout.actual" id
  and stderr_file = Format.asprintf "%s.stderr.actual" id in
  let outputs = [ (".stdout", stdout_file); (".stderr", stderr_file) ] in
  let fd f = Unix.openfile f [ O_WRONLY; O_CREAT; O_TRUNC ] 0o644 in
  let o = fd stdout_file and e = fd stderr_file in
  let cwd = Sys.getcwd () in
  let c6c = if Filename.is_relative c6c then Filename.concat cwd c6c else c6c in
  Sys.chdir (Filename.dirname file);
  let stdin = Unix.openfile "/dev/null" [ O_RDONLY ] 0 in
  let run_command prog args =
    let pid =
      match Unix.fork () with
      | 0 ->
          ignore (Unix.setsid ());
          Unix.dup2 stdin Unix.stdin;
          Unix.dup2 o Unix.stdout;
          Unix.dup2 e Unix.stderr;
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
  (* c6c exits 2 when the file has an error, and its diagnostics say so. Any
     other failure ends stderr with the exit status, so it can't pass for a
     success. `c6c run` can also exit 2 because the program did. *)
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
  record_failure (run_command c6c ((command :: flags file) @ [ file ]));
  Unix.close stdin;
  Sys.chdir cwd;
  Unix.close o;
  Unix.close e;
  outputs
  |> List.iter (fun (ext, f) ->
      if (Unix.stat f).st_size = 0 && not (List.mem ext keep) then Sys.remove f)
