type verdict =
  | Accepted
  | Rejected of { messages : string list; report : string }
  | Raised of string

let rec remove path =
  if Sys.is_directory path then (
    Sys.readdir path
    |> Array.iter (fun name -> remove (Filename.concat path name));
    Sys.rmdir path)
  else Sys.remove path

let in_new_directory f =
  let directory = Filename.temp_dir "clam-random" "" in
  let path = Path.of_string directory in
  Fun.protect
    ~finally:(fun () -> remove directory)
    (fun () -> Fs.in_directory path f)

let write name text = Fs.write (Path.of_string name) text

let errors_in ({ path; text; diagnostics } : Driver.source) =
  let file = Report.file ~name:path text in
  List.filter Source.Diagnostic.is_error diagnostics
  |> List.map (fun (diagnostic : Source.Diagnostic.t) ->
      (diagnostic.message, Report.render file diagnostic))

let options : Driver.options =
  {
    project_root = Path.here;
    include_paths = [];
    defines = [];
    header_directories = C_compiler.(header_directories clang);
    verify = true;
    line_directives = false;
    constexpr_steps = Core_eval.default_steps;
    constexpr_depth = Core_eval.default_depth;
  }

let rejected errors =
  let messages, reports = List.split errors in
  Rejected { messages; report = String.concat "\n" reports }

let check files =
  let errors_of file =
    match Driver.check options (Path.of_string file) with
    | Ok { sources; output = _ } -> List.concat_map errors_in sources
    | Error failure -> failwith failure
  in
  match List.concat_map errors_of files with
  | [] -> Accepted
  | errors -> rejected errors
  | exception e -> Raised (Printexc.to_string e)

let lower file =
  match Driver.lower options (Path.of_string file) with
  | Ok { output = Some { core; functors; _ }; sources = _ } ->
      Ok (core :: Option.to_list functors)
  | Ok { output = None; sources } ->
      Error (rejected (List.concat_map errors_in sources))
  | Error failure -> failwith failure
  | exception e -> Error (Raised (Printexc.to_string e))

(* The names of the C files that [file] is compiled to. *)
let c_of role file =
  match Driver.compile options role (Path.of_string file) with
  | Ok { output = Some { c; functors; _ }; sources = _ } ->
      let write suffix text =
        let name = file ^ suffix in
        write name text;
        name
      in
      write ".c" c :: List.map (write ".functors.c") (Option.to_list functors)
  | Ok { output = None; sources } ->
      List.concat_map errors_in sources
      |> List.map (fun (_, report) -> report)
      |> String.concat "\n" |> failwith
  | Error failure -> failwith failure

let compile ~root others =
  match c_of Root root @ List.concat_map (c_of Module) others with
  | exception e -> Error (Printexc.to_string e)
  | files -> (
      write "clam.h" Driver.header;
      write "runtime.c" Driver.runtime;
      let executable = "./program" in
      let said, outcome =
        Process.fold_lines
          (On_path C_compiler.(name clang))
          (C_backend.compiler_flags
          @ Build_plan.c_flags_of_environment ()
          @ [ "-O0"; "-o"; executable; "runtime.c" ]
          @ files)
          ~init:[]
          ~f:(fun lines line -> line :: lines)
      in
      match outcome with
      | Exited 0 -> Ok (Path.of_string executable)
      | Exited _ | Killed_by _ -> Error (String.concat "\n" (List.rev said)))
