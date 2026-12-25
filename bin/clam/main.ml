open Cmdliner

(* What went wrong that no diagnostic says. *)
exception Failed of string

let failed = 2

(* Programs *)

let is_executable path =
  match Unix.access path [ X_OK ] with
  | () -> not (Sys.is_directory path)
  | exception Unix.Unix_error _ -> false

let on_path name =
  Sys.getenv_opt "PATH" |> Option.value ~default:"" |> String.split_on_char ':'
  |> List.map (fun directory -> Filename.concat directory name)
  |> List.find_opt is_executable

let find_program name =
  match on_path name with
  | Some path -> path
  | None -> raise (Failed (Format.asprintf "`%s` is not on the PATH" name))

(* The one that was installed with this program, if there is one. *)
let find_compiler () =
  let beside = Filename.concat (Filename.dirname Sys.executable_name) "clamc" in
  if is_executable beside then beside else find_program "clamc"

(* Running ninja *)

(* What ninja says itself when a command fails: the output, the command and that
   it stopped. The rest is what the commands print. *)
type line = Command_next | Of_ninja | Printed

let classify line =
  if String.starts_with ~prefix:"FAILED: " line then Command_next
  else if String.starts_with ~prefix:"ninja: build stopped" line then Of_ninja
  else Printed

(* How much of what ninja says is shown. *)
type detail = Only_errors | Each_step

let rec print_errors channel =
  match In_channel.input_line channel with
  | None -> ()
  | Some line ->
      (match classify line with
      | Command_next -> ignore (In_channel.input_line channel)
      | Of_ninja -> ()
      | Printed -> prerr_endline line);
      print_errors channel

let print_output detail channel =
  match detail with
  | Only_errors -> print_errors channel
  | Each_step -> In_channel.input_all channel |> prerr_string

let run_ninja ~manifest ~targets ~jobs ~detail =
  let jobs = Option.to_list jobs |> List.map (Format.asprintf "-j%d") in
  let quiet =
    match detail with Only_errors -> [ "--quiet" ] | Each_step -> []
  in
  let args = [ "ninja"; "-k"; "0"; "-f"; manifest ] @ quiet @ jobs @ targets in
  let read, write = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process (find_program "ninja") (Array.of_list args) Unix.stdin
      write write
  in
  Unix.close write;
  let channel = Unix.in_channel_of_descr read in
  print_output detail channel;
  In_channel.close channel;
  match Unix.waitpid [] pid with
  | _, WEXITED 0 -> Ok ()
  | _, (WEXITED _ | WSIGNALED _ | WSTOPPED _) -> Error ()

(* Files *)

let rec make_directory path =
  if not (Sys.file_exists path) then (
    make_directory (Filename.dirname path);
    try Sys.mkdir path 0o777 with Sys_error _ when Sys.file_exists path -> ())

(* So that two builds do not run ninja in one directory at once. The system
   releases the lock when the program ends, in any way. *)
let with_lock directory f =
  let path = Filename.concat directory "lock" in
  let lock = Unix.openfile path [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o666 in
  Fun.protect ~finally:(fun () -> Unix.close lock) @@ fun () ->
  Unix.lockf lock F_LOCK 0;
  f ()

let read path = In_channel.with_open_bin path In_channel.input_all

let write path text =
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel text)

(* Commands *)

type settings = {
  options : Build_plan.options;
  build_dir : string option;
  jobs : int option;
  detail : detail;
}

let scan path =
  match Driver.scan path with
  | Ok (root :: others) -> (root, others)
  | Ok [] -> failwith "a program has no modules"
  | Error message -> raise (Failed message)

(* Those of every module, also of one that did not have to be compiled again. *)
let print_warnings plan =
  Build_plan.warnings plan
  |> List.filter Sys.file_exists
  |> List.iter (fun path -> prerr_string (read path))

(* How far a program is built. *)
type goal = Check | Executable

(* The path of the executable, if there are no errors. It is only made if that
   is the goal. *)
let build goal { options; build_dir; jobs; detail } ~output file =
  let name = Filename.remove_extension (Filename.basename file) in
  let build_dir =
    Option.value build_dir ~default:(Filename.concat "target" name)
  in
  let output = Option.value output ~default:(Filename.concat build_dir name) in
  let root, others = scan file in
  let compiler = find_compiler () in
  let plan : Build_plan.t =
    { compiler; build_dir; options; root; others; output }
  in
  make_directory build_dir;
  with_lock build_dir @@ fun () ->
  let manifest = Filename.concat build_dir "build.ninja" in
  write manifest (Build_plan.ninja plan);
  let targets =
    match goal with Check -> [ Build_plan.checked plan ] | Executable -> []
  in
  let result = run_ninja ~manifest ~targets ~jobs ~detail in
  print_warnings plan;
  Result.map (fun () -> output) result

let reporting f =
  let fail message =
    Format.eprintf "clam: %s@." message;
    failed
  in
  match f () with
  | status -> status
  | exception (Failed message | Sys_error message) -> fail message
  | exception Unix.Unix_error (error, _, file) ->
      fail (Format.asprintf "%s: %s" file (Unix.error_message error))

let build_command goal settings output file =
  reporting @@ fun () ->
  match build goal settings ~output file with Ok _ -> 0 | Error () -> failed

(* As a shell reports it. *)
let exit_status : Unix.process_status -> int = function
  | WEXITED status -> status
  | WSIGNALED signal | WSTOPPED signal -> 128 + Sys.signal_to_int signal

let execute program =
  let program =
    if Filename.is_implicit program then
      Filename.concat Filename.current_dir_name program
    else program
  in
  let pid =
    Unix.create_process program [| program |] Unix.stdin Unix.stdout Unix.stderr
  in
  let _, status = Unix.waitpid [] pid in
  exit_status status

let run_command settings file =
  reporting @@ fun () ->
  match build Executable settings ~output:None file with
  | Ok program -> execute program
  | Error () -> failed

let settings =
  let library_paths =
    Flags.each "L" ~docv:"DIR" ~doc:"Look for libraries in $(docv)."
  in
  let libraries = Flags.each "l" ~docv:"LIBRARY" ~doc:"Link with $(docv)." in
  let build_dir =
    Arg.(
      value
      & opt (some string) None
      & info [ "build-dir" ] ~docv:"DIR"
          ~doc:"Keep the build's files in $(docv), not in `target/NAME`.")
  in
  let jobs =
    Arg.(
      value
      & opt (some int) None
      & info [ "j" ] ~docv:"N" ~doc:"Run at most $(docv) compilers at once.")
  in
  let detail =
    Arg.(
      value
      & vflag Only_errors
          [ (Each_step, info [ "v"; "verbose" ] ~doc:"Show each step.") ])
  in
  let make include_paths defines library_paths libraries build_dir jobs detail =
    let options : Build_plan.options =
      { include_paths; defines; library_paths; libraries }
    in
    { options; build_dir; jobs; detail }
  in
  Term.(
    const make $ Flags.include_paths $ Flags.defines $ library_paths $ libraries
    $ build_dir $ jobs $ detail)

let file = Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE")

let output =
  Arg.(
    value
    & opt (some string) None
    & info [ "o" ] ~docv:"OUT"
        ~doc:"Write the executable to $(docv), not among the build's files.")

let build_cmd =
  Cmd.v
    (Cmd.info "build" ~doc:"Build the program whose root is FILE.")
    Term.(const (build_command Executable) $ settings $ output $ file)

let check_cmd =
  Cmd.v
    (Cmd.info "check"
       ~doc:
         "Report the errors in the program whose root is FILE, without making \
          an executable.")
    Term.(const (build_command Check) $ settings $ const None $ file)

let run_cmd =
  Cmd.v
    (Cmd.info "run"
       ~doc:
         "Build the program whose root is FILE, run it and exit as it does. If \
          a signal stops it, the exit status is 128 and the signal's number.")
    Term.(const run_command $ settings $ file)

let () =
  Cmd.group
    (Cmd.info "clam" ~doc:"Build Clam programs, with ninja.")
    [ check_cmd; build_cmd; run_cmd ]
  |> Cmd.eval' |> exit
