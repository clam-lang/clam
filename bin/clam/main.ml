(* `clam`: creates, checks, builds and runs programs.

     clam run main.clm
         |
         |  Driver.modules_of_program  the modules of the program
         |  Build_plan.ninja           writes target/main/build.ninja
         v
       ninja                           runs `clamc` and `clang` for what changed
         |
         |  print_warnings             those of every module
         v
       target/main/main                the program

   `clam build` stops before the last step, and `clam check` runs only `clamc`.
   Without a file, {!Project} finds the package that is meant. *)

open Cmdliner

(* What went wrong that no diagnostic says. *)
exception Failed of string

let failed = 2

(* Programs *)

type tools = { compiler : Path.t; ninja : Path.t }

let require name =
  match Process.find_on_path name with
  | Some path -> path
  | None -> raise (Failed (Format.asprintf "`%s` is not on the PATH" name))

(* The one that was installed with this program, if there is one. *)
let find_compiler () =
  let beside =
    Path.of_string Sys.executable_name
    |> Path.parent
    |> Option.map (fun directory -> Path.(directory / "clamc"))
  in
  match beside with
  | Some path when Fs.is_executable path -> path
  | Some _ | None -> require "clamc"

(* How much of what ninja says is shown. *)
type detail = Only_errors | Each_step

type settings = {
  options : Build_plan.options;
  build_dir : Path.t option;
  jobs : int option;
  detail : detail;
}

(* The paths stay right in another working directory. What ninja runs finds
   the C compiler itself, so here it is only an error that says more than
   ninja's. *)
let find_tools { options = { c_compiler; _ }; _ } =
  C_compiler.find c_compiler
  |> Result.iter_error (fun reason -> raise (Failed reason));
  let absolute = Path.join (Fs.working_directory ()) in
  { compiler = absolute (find_compiler ()); ninja = absolute (require "ninja") }

(* Running ninja *)

(* The lines that ninja prints itself when a command fails, among those that the
   commands print:

     FAILED: [code=2] target/main/...  Command_next
     clamc -g main.clm -o ...          the command, which is one line
     error: mismatched types           Printed
     ninja: build stopped: ...         Of_ninja

   A user has no need of the first two and the last. *)
type line = Command_next | Of_ninja | Printed

let classify line =
  if String.starts_with ~prefix:"FAILED: " line then Command_next
  else if String.starts_with ~prefix:"ninja: build stopped" line then Of_ninja
  else Printed

(* What the line before says about the next one. *)
type next = Any | Command
type shown = Nothing | Something
type output = { next : next; shown : shown }

(* Prints a line from ninja, if it is to be shown. *)
let print_line detail { next; shown } line =
  match (detail, next, classify line) with
  | Each_step, _, _ | Only_errors, Any, Printed ->
      prerr_endline line;
      { next = Any; shown = Something }
  | Only_errors, Any, Command_next -> { next = Command; shown }
  | Only_errors, Any, Of_ninja | Only_errors, Command, _ ->
      { next = Any; shown }

(* If a step has failed and there is no error to show, that is a bug here, and the
   user has to hear of it. *)
let failed_in_silence () =
  prerr_endline
    "clam: the build failed and nothing says why, which is a bug in clam; run \
     it again with `-v` to see the step"

(* Runs ninja on the file [manifest] and waits for it. `-k 0` has it go on after
   an error, so that the errors of every module are reported. An error is what the
   steps have [shown]. *)
let run_ninja ninja ~manifest ~targets ~jobs ~detail =
  let jobs = Option.to_list jobs |> List.map (Format.asprintf "-j%d") in
  let quiet =
    match detail with Only_errors -> [ "--quiet" ] | Each_step -> []
  in
  let args =
    [ "-k"; "0"; "-f"; Path.to_string manifest ] @ quiet @ jobs @ targets
  in
  let init = { next = Any; shown = Nothing } in
  match Process.fold_lines (At ninja) args ~init ~f:(print_line detail) with
  | { next = Any | Command; _ }, Exited 0 -> Ok ()
  | { shown; _ }, (Exited _ | Killed_by _) -> Error shown

(* Files *)

(* So that two builds do not run ninja in one directory at once. The system
   releases the lock when the program ends, in any way. *)
let with_lock directory f =
  let path = Path.(directory / "build.lock") in
  let lock =
    Unix.openfile (Path.to_string path) [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o666
  in
  Fun.protect ~finally:(fun () -> Unix.close lock) @@ fun () ->
  Unix.lockf lock F_LOCK 0;
  f ()

(* Commands *)

let scan ~include_paths path =
  match Driver.modules_of_program ~include_paths path with
  | Ok (root :: others) -> (root, others)
  | Ok [] -> failwith "a program has no modules"
  | Error message -> raise (Failed message)

(* Those of every module, also of one that did not have to be compiled again. *)
let print_warnings plan =
  Build_plan.warnings plan |> List.filter Fs.exists |> Warnings_file.read_all
  |> List.iter prerr_string

(* Each step prints only the errors of its own module. One that was stopped by an
   error in another file is shown here, unless the step of that file has printed
   it. *)
let print_errors_in_other_files shown plan =
  let errors =
    Build_plan.errors plan |> List.filter Fs.exists
    |> Errors_file.read_unprinted
  in
  match (shown, errors) with
  | Nothing, [] -> failed_in_silence ()
  | (Nothing | Something), _ -> List.iter prerr_string errors

(* How far a program is built. *)
type goal = Check | Executable

(* Builds the program whose root is [file], a file in [project_root]. The result
   is the path of the executable, if there are no errors. It is only made if that
   is the goal. *)
let build goal tools { options; build_dir; jobs; detail } ~project_root ~output
    ~name file =
  let build_dir =
    Option.value build_dir ~default:Path.(of_string "target" / name)
  in
  let output = Option.value output ~default:Path.(build_dir / name) in
  let root, others = scan ~include_paths:options.include_paths file in
  let plan : Build_plan.t =
    {
      compiler = tools.compiler;
      build_dir;
      project_root;
      options;
      root;
      others;
      output;
    }
  in
  Fs.make_directory build_dir;
  with_lock build_dir @@ fun () ->
  let manifest = Path.(build_dir / "build.ninja") in
  Fs.write manifest (Build_plan.ninja plan);
  let targets =
    match goal with
    | Check -> [ Path.to_string (Build_plan.check_target plan) ]
    | Executable -> []
  in
  Build_plan.errors plan |> List.filter Fs.exists |> List.iter Fs.remove;
  let result =
    Trace_core.with_span ~__FILE__ ~__LINE__ "ninja" @@ fun _ ->
    run_ninja tools.ninja ~manifest ~targets ~jobs ~detail
  in
  let result =
    Result.map_error
      (fun shown -> print_errors_in_other_files shown plan)
      result
  in
  print_warnings plan;
  Result.map (fun () -> output) result

(* The directory of the file is the project's root, so that the build is the same
   from each directory that it is started in. *)
let build_file goal settings ~output file =
  let project_root = Path.parent file |> Option.value ~default:Path.here in
  match Path.file_stem file with
  | Some name ->
      build goal (find_tools settings) settings ~project_root ~output ~name file
  | None -> raise (Failed (Format.asprintf "`%a` is not a file" Path.pp file))

let or_fail pp_error = function
  | Ok value -> value
  | Error error -> raise (Failed (Format.asprintf "%a" pp_error error))

(* The paths in the settings, which are from the directory that the command was
   given in. *)
let settings_from directory settings =
  let absolute = Path.join directory in
  let { include_paths; library_paths; _ } : Build_plan.options =
    settings.options
  in
  {
    settings with
    options =
      {
        settings.options with
        include_paths = List.map absolute include_paths;
        library_paths = List.map absolute library_paths;
      };
    build_dir = Option.map absolute settings.build_dir;
  }

(* A package is built in the root of its project, so that its build is the same
   from each directory in it. *)
let build_package goal settings ~output (project : Project.t)
    (package : Project.package) =
  let here = Fs.working_directory () in
  let tools = find_tools settings in
  let output = Option.map (Path.join here) output in
  let name = Manifest.Name.to_string package.name in
  Fs.in_directory project.root (fun () ->
      build goal tools
        (settings_from here settings)
        ~project_root:Path.here ~output ~name
        (Project.main_file package))
  |> Result.map (Path.join project.root)

(* What a command is given. *)
type program = File of Path.t | Packages of Manifest.Name.t option

let find_project () =
  Project.find ~from:(Fs.working_directory ()) |> or_fail Project.pp_error

let select name project =
  Project.select name project |> or_fail Project.pp_error

let not_one_package what packages =
  let message =
    Format.asprintf
      {|%s
    = note: the workspace has %a
    = help: choose one with `-p`|}
      what Project.pp_names packages
  in
  raise (Failed message)

(* An error in one package does not stop the others. *)
let build_packages goal settings ~output project packages =
  let reject option =
    not_one_package
      (Format.asprintf "`%s` can only be used with one package" option)
      packages
  in
  if Option.is_some output then reject "-o";
  if Option.is_some settings.build_dir then reject "--build-dir";
  packages
  |> List.map (build_package goal settings ~output:None project)
  |> List.fold ~init:(Ok ()) (fun all result ->
      match (all, result) with
      | Ok (), Ok (_ : Path.t) -> Ok ()
      | Error (), _ | _, Error () -> Error ())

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

(* Build the program and go on with [one], or with [several] if it is more than
   one package. *)
let build_program goal settings ~output ~one ~several = function
  | File file -> build_file goal settings ~output file |> one
  | Packages name -> (
      let project = find_project () in
      match select name project with
      | [ package ] ->
          build_package goal settings ~output project package |> one
      | packages -> several project packages)

let status_of = function Ok _ -> 0 | Error () -> failed

let build_command goal () settings output program =
  reporting @@ fun () ->
  build_program goal settings ~output program ~one:status_of
    ~several:(fun project packages ->
      build_packages goal settings ~output project packages |> status_of)

(* As a shell reports it. *)
let exit_status : Process.outcome -> int = function
  | Exited status -> status
  | Killed_by signal -> 128 + Sys.signal_to_int signal

let run_command arguments settings program =
  reporting @@ fun () ->
  build_program Executable settings ~output:None program
    ~one:(function
      | Ok program -> Process.run (At program) arguments |> exit_status
      | Error () -> failed)
    ~several:(fun _ packages ->
      not_one_package "cannot tell which package to run" packages)

let create_command create () name directory =
  reporting @@ fun () ->
  let name = create ~name directory |> or_fail Scaffold.pp_error in
  Format.eprintf "created package `%s`@." (Manifest.Name.to_string name);
  0

(* What is before the first `--`, and what is after it. Cmdliner would take the
   second for more positional arguments, such as FILE. *)
let rec split_arguments = function
  | [] -> ([], [])
  | "--" :: program's -> ([], program's)
  | argument :: rest ->
      let own, program's = split_arguments rest in
      (argument :: own, program's)

let own_arguments, program_arguments = split_arguments Sys.args

(* For a command that runs no program. *)
let no_program_arguments =
  let check = function
    | [] -> `Ok ()
    | _ :: _ -> `Error (true, "only `clam run` takes arguments after `--`")
  in
  Term.(ret (const check $ const program_arguments))

let some_path = Arg.some Flags.path

type feature = Verify | Constexpr_steps of int | Constexpr_depth of int

let features =
  Flags.features
    [
      (Flags.verify, Plain Verify);
      (Flags.constexpr_steps, With_number (fun steps -> Constexpr_steps steps));
      (Flags.constexpr_depth, With_number (fun depth -> Constexpr_depth depth));
    ]
    ~docv:"FEATURE"
    ~doc:
      (Flags.verify_doc ^ " " ^ Flags.constexpr_steps_doc ^ " "
     ^ Flags.constexpr_depth_doc)

let verify =
  features
  |> Term.map
       (List.exists (function
         | Verify -> true
         | Constexpr_steps _ | Constexpr_depth _ -> false))

(* Of several limits the last counts. *)
let constexpr_steps =
  features
  |> Term.map
       (List.fold ~init:None (fun steps -> function
         | Constexpr_steps given -> Some given
         | Verify | Constexpr_depth _ -> steps))

let constexpr_depth =
  features
  |> Term.map
       (List.fold ~init:None (fun depth -> function
         | Constexpr_depth given -> Some given
         | Verify | Constexpr_steps _ -> depth))

let c_compiler_env =
  Cmd.Env.info "CLAM_CC"
    ~doc:
      "The C compiler to use instead of $(b,clang), by its name on the \
       $(b,PATH) or by its path, and without options. It compiles and links \
       the C, and says where C headers are. Only clang is officially supported \
       for now. $(env) can name another compiler, such as GCC, but it is not \
       tested and may not work."

let c_flags_env =
  Cmd.Env.info "CFLAGS"
    ~doc:
      "Options for $(b,clang), given after those of $(b,clam), when it \
       compiles and when it links, as for $(b,-fsanitize=address)."

let settings =
  let library_paths =
    Flags.repeated_option "L" ~docv:"DIR" ~doc:"Look for libraries in $(docv)."
    |> Flags.paths
  in
  let libraries =
    Flags.repeated_option "l" ~docv:"LIBRARY" ~doc:"Link with $(docv)."
  in
  let build_dir =
    Arg.(
      value & opt some_path None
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
  let make include_paths defines verify constexpr_steps constexpr_depth
      library_paths libraries build_dir jobs detail =
    let options : Build_plan.options =
      {
        include_paths;
        defines;
        verify;
        constexpr_steps;
        constexpr_depth;
        library_paths;
        libraries;
        c_compiler = C_compiler.of_environment ();
        c_flags = Build_plan.c_flags_of_environment ();
      }
    in
    { options; build_dir; jobs; detail }
  in
  Term.(
    const make $ Flags.include_paths $ Flags.defines $ verify $ constexpr_steps
    $ constexpr_depth $ library_paths $ libraries $ build_dir $ jobs $ detail)

let package_name =
  let parse text =
    Manifest.Name.of_string text
    |> Option.to_result
         ~none:
           (`Msg
              (Format.asprintf "invalid package name `%s`: %s" text
                 Manifest.Name.rule))
  in
  let pp ppf name = Format.pp_print_string ppf (Manifest.Name.to_string name) in
  Arg.conv (parse, pp)

let program =
  let file =
    Arg.(
      value & pos 0 some_path None
      & info [] ~docv:"FILE"
          ~doc:
            "The root module of the program. Without it, the program is the \
             package that the working directory is in, and its root module is \
             `src/main.clm`. In a workspace and in none of its packages, it is \
             each of them.")
  in
  let package =
    Arg.(
      value
      & opt (some package_name) None
      & info [ "p"; "package" ] ~docv:"NAME"
          ~doc:"Take the package of the workspace that is named $(docv).")
  in
  let make file package =
    match (file, package) with
    | Some _, Some _ -> `Error (true, "`-p` cannot be used with a FILE")
    | Some file, None -> `Ok (File file)
    | None, name -> `Ok (Packages name)
  in
  Term.(ret (const make $ file $ package))

let output =
  Arg.(
    value & opt some_path None
    & info [ "o" ] ~docv:"OUT"
        ~doc:"Write the executable to $(docv), not among the build's files.")

let build_cmd =
  Cmd.v
    (Cmd.info "build"
       ~envs:[ c_compiler_env; c_flags_env ]
       ~doc:"Build a package, or the program whose root is FILE.")
    Term.(
      const (build_command Executable)
      $ no_program_arguments $ settings $ output $ program)

let check_cmd =
  Cmd.v
    (Cmd.info "check" ~envs:[ c_compiler_env ]
       ~doc:
         "Report the errors in a package, or in the program whose root is \
          FILE, without making an executable.")
    Term.(
      const (build_command Check)
      $ no_program_arguments $ settings $ const None $ program)

let run_cmd =
  Cmd.v
    (Cmd.info "run"
       ~envs:[ c_compiler_env; c_flags_env ]
       ~doc:
         "Build a package, or the program whose root is FILE, run it and exit \
          as it does. If a signal stops it, the exit status is 128 and the \
          signal's number. What follows `--` is given to the program.")
    Term.(const run_command $ const program_arguments $ settings $ program)

let name =
  Arg.(
    value
    & opt (some string) None
    & info [ "name" ] ~docv:"NAME"
        ~doc:"Name the package $(docv), and not after its directory.")

let new_cmd =
  let directory =
    Arg.(required & pos 0 some_path None & info [] ~docv:"PATH")
  in
  Cmd.v
    (Cmd.info "new" ~doc:"Create a package in a new directory, PATH.")
    Term.(
      const (create_command Scaffold.create)
      $ no_program_arguments $ name $ directory)

let init_cmd =
  let directory =
    Arg.(
      value & pos 0 Flags.path Path.here
      & info [] ~docv:"PATH" ~doc:"The directory.")
  in
  Cmd.v
    (Cmd.info "init"
       ~doc:"Create a package in a directory that exists, keeping its files.")
    Term.(
      const (create_command Scaffold.init)
      $ no_program_arguments $ name $ directory)

let () =
  exit
  @@ Trace_file.with_file_if_asked ~program:"clam"
  @@ fun () ->
  Cmd.group
    (Cmd.info "clam" ~doc:"Create, build and run Clam programs.")
    [ new_cmd; init_cmd; check_cmd; build_cmd; run_cmd ]
  |> Cmd.eval' ~argv:(Array.of_list (Sys.executable_name :: own_arguments))
