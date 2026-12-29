(* `clamc`: compiles one module to C, and starts no other program to do so but
   the C compiler, to ask where the headers of C are.

     clamc main.clm                  prints the C
     clamc -fsyntax-only main.clm    only reports the errors
     clamc --emit-core main.clm      prints Core
     clamc --runtime                 prints the C that a program needs once

   The options that `clam` gives it in a build are at the top of {!Build_plan}.

   It exits with 0 if there is no error in the module, and with 2 if there
   is. *)

open Cmdliner

(* The diagnostics of a file, as they are shown to people. *)
let render ({ path; text; diagnostics } : Driver.source) =
  let file = Report.file ~name:path text in
  diagnostics
  |> List.map (fun d -> Report.render file d ^ "\n")
  |> String.concat ""

let failed = 2

let fail message =
  Format.eprintf "clamc: %s@." message;
  failed

(* Whose errors are printed. *)
type reported =
  | Every_file
  | Own_files  (** the module's and its interface's *)

let is_reported reported ~module_ (source : Driver.source) =
  match reported with
  | Every_file -> true
  | Own_files ->
      Path.equal
        (Path.without_extension source.path)
        (Path.without_extension module_)

let read path =
  match Fs.read path with text -> Some text | exception Sys_error _ -> None

(* A file that has the text already keeps its time, so that a build knows that
   nothing which is made from it changes. *)
let write path text = if read path <> Some text then Fs.write path text
let remove path = if Fs.exists path then Fs.remove path

(* Prints what the driver found, and calls [f] with the output if there is one.
   The result is the exit status:

     the driver gives      printed        the file [warnings]      status
     --------------------  -------------  -----------------------  ------
     a failure             the message    is removed               2
     errors                all of them    is removed               2
     an output             nothing        gets the warnings        0

   With no file [warnings], they are printed also when there is an output. The
   file is removed as one from an earlier time would be wrong. *)
let finish ?warnings reported path ~f result =
  let without_result () =
    Option.iter remove warnings;
    failed
  in
  match result with
  | Error message ->
      ignore (fail message);
      without_result ()
  | Ok ({ sources; output } : _ Driver.outcome) -> (
      let found =
        List.filter (is_reported reported ~module_:path) sources
        |> List.map render |> String.concat ""
      in
      match output with
      | None ->
          prerr_string found;
          without_result ()
      | Some output ->
          (match warnings with
          | None -> prerr_string found
          | Some path -> write path found);
          f output;
          0)

(* A path in a makefile, as a C compiler writes one: `my\ file.clm`. *)
let escape path =
  Path.to_string path |> String.to_seq
  |> Seq.map (function
    | (' ' | '#' | '\\') as c -> Format.asprintf "\\%c" c
    | '$' -> "$$"
    | c -> String.make 1 c)
  |> List.of_seq |> String.concat ""

(* The files that [output] was made from, as a rule of a makefile. Ninja reads
   it to know when to make [output] again:

     main.c: \
       main.clm \
       counter.clmi *)
let write_depfile ~output files path =
  (escape output ^ ":") :: List.map escape files
  |> String.concat " \\\n  " |> Format.asprintf "%s\n" |> Fs.write path

type output = {
  path : Path.t option;
  depfile : Path.t option;
  warnings : Path.t option;
}

let write_output { path; _ } text =
  match path with None -> print_string text | Some path -> write path text

let write_compiled output text files =
  write_output output text;
  match output with
  | { path = Some output; depfile = Some depfile; _ } ->
      write_depfile ~output files depfile
  | { path = None; _ } | { depfile = None; _ } -> ()

(* What a module is compiled to. *)
type emitted = C | Core

let compile options emitted reported role output path =
  let finish ~f = finish ?warnings:output.warnings reported path ~f in
  match emitted with
  | C ->
      Driver.compile options role path
      |> finish ~f:(fun ({ c; files } : Driver.compiled) ->
          write_compiled output c files)
  | Core ->
      Driver.lower options path
      |> finish ~f:(fun ({ core; files } : Driver.lowered) ->
          write_compiled output (Format.asprintf "%a@." Core_text.pp core) files)

(* What every program needs, whatever its modules. *)
type shared = Runtime | Header

let shared_option = function
  | Runtime -> "--runtime"
  | Header -> "--runtime-header"

let write_shared output shared =
  let text =
    match shared with Runtime -> Driver.runtime | Header -> Driver.header
  in
  write_output output text;
  0

(* How far a file is taken. *)
type action = Parse | Resolve | Check | Compile

let run_on path action options emitted reported role output =
  match action with
  | Parse -> Driver.parse options path |> finish reported path ~f:ignore
  | Resolve -> Driver.resolve options path |> finish reported path ~f:ignore
  | Check -> Driver.check options path |> finish reported path ~f:ignore
  | Compile -> compile options emitted reported role output path

type input = Shared of shared | Module_file

let run input action options emitted reported role output path =
  match (input, path) with
  | Shared shared, None -> write_shared output shared
  | Module_file, Some path ->
      run_on path action options emitted reported role output
  | Shared shared, Some _ ->
      fail (Format.asprintf "`%s` takes no file" (shared_option shared))
  | Module_file, None -> fail "there is no file to compile"

type feature = Only of action | Verify

(* Of several stages the last counts. *)
let action_of features =
  features
  |> List.fold ~init:Compile (fun action -> function
    | Only stage -> stage
    | Verify -> action)

let features =
  Flags.features
    [
      ("syntax-only", Only Check);
      ("parse-only", Only Parse);
      ("resolve-only", Only Resolve);
      (Flags.verify, Verify);
    ]
    ~docv:"FEATURE"
    ~doc:
      ("`-fsyntax-only` only reports errors, and finds all of them. \
        `-fparse-only` and `-fresolve-only` stop earlier. " ^ Flags.verify_doc)

let action = Term.map action_of features

let verify =
  features
  |> Term.map (List.exists (function Verify -> true | Only _ -> false))

let input =
  Arg.(
    value
    & vflag Module_file
        [
          ( Shared Runtime,
            info [ "runtime" ]
              ~doc:"Write the C that every program needs once. Takes no FILE."
          );
          ( Shared Header,
            info [ "runtime-header" ]
              ~doc:
                "Write `clam.h`, which the C of every module includes. Takes \
                 no FILE." );
        ])

let line_directives =
  Arg.(
    value & flag
    & info [ "g" ]
        ~doc:
          "Say in the C which line of FILE each line was made from. A debugger \
           then shows FILE and not the C.")

let project_root =
  Arg.(
    value & opt Flags.path Path.here
    & info [ "project-root" ] ~docv:"DIR"
        ~doc:
          "Make the names in the C from the path of each module from DIR, \
           which is the working directory if it is not given. All modules of a \
           program have to be compiled with the same DIR.")

let options =
  let make project_root include_paths defines verify line_directives :
      Driver.options =
    { project_root; include_paths; defines; verify; line_directives }
  in
  Term.(
    const make $ project_root $ Flags.include_paths $ Flags.defines $ verify
    $ line_directives)

let emitted =
  Arg.(
    value
    & vflag C
        [
          ( Core,
            info [ "emit-core" ]
              ~doc:
                "Write Core, which the compiler makes of a module before it \
                 writes C, and not the C. It is for finding mistakes in the \
                 compiler." );
        ])

let reported =
  Arg.(
    value
    & vflag Every_file
        [
          ( Own_files,
            info [ "own-errors" ]
              ~doc:
                "Do not print the errors of the modules that FILE includes. \
                 For a build that compiles those too." );
        ])

let role =
  Arg.(
    value
    & vflag Driver.Module
        [
          ( Driver.Root,
            info [ "root" ] ~doc:"The program starts at the `main` of FILE." );
        ])

let output =
  let path =
    Arg.(
      value
      & opt (some Flags.path) None
      & info [ "o" ] ~docv:"OUT"
          ~doc:"Write the C or the Core to $(docv), if it is not there already.")
  in
  let depfile =
    Arg.(
      value
      & opt (some Flags.path) None
      & info [ "depfile" ] ~docv:"PATH"
          ~doc:
            "Write the files that were read to $(docv), as a makefile's rule \
             (with `-o`).")
  in
  let warnings =
    Arg.(
      value
      & opt (some Flags.path) None
      & info [ "warnings" ] ~docv:"PATH"
          ~doc:
            "Write the warnings to $(docv) and do not print them, if there are \
             no errors. If there are, remove $(docv).")
  in
  let make path depfile warnings = { path; depfile; warnings } in
  Term.(const make $ path $ depfile $ warnings)

let file = Arg.(value & pos 0 (some Flags.path) None & info [] ~docv:"FILE")

(* A compiler is over soon: it is worth more memory to collect less often. *)
let () = Gc.set { (Gc.get ()) with space_overhead = 200 }

let () =
  Cmd.v
    (Cmd.info "clamc"
       ~doc:"Compile one Clam module to C. `clam` builds a program.")
    Term.(
      const run $ input $ action $ options $ emitted $ reported $ role $ output
      $ file)
  |> Cmd.eval' |> exit
