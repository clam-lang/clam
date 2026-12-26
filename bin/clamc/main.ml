open Cmdliner

let front_end src =
  let lexed = Lexer.run src in
  let _tree, parse_diagnostics = Parser.parse_file lexed.tokens in
  lexed.diagnostics @ parse_diagnostics

let render ({ path; text; diagnostics } : Driver.source) =
  let file = Report.file ~name:path text in
  diagnostics
  |> List.map (fun d -> Report.render ~color:false file d ^ "\n")
  |> String.concat ""

let report source = prerr_string (render source)
let failed = 2

let exit_status diagnostics =
  if List.exists Source.Diagnostic.is_error diagnostics then failed else 0

let fail message =
  Format.eprintf "clamc: %s@." message;
  failed

let parse path =
  match Fs.read path with
  | exception Sys_error message -> fail message
  | src ->
      let name =
        Path.file_name path |> Option.fold ~none:path ~some:Path.of_string
      in
      let diagnostics = Source.Diagnostic.sort_by_position (front_end src) in
      report { path = name; text = src; diagnostics };
      exit_status diagnostics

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

(* Print what the driver found, and do something with the result if there is
   one. If there is, all that was found is warnings, which go to the file
   [warnings] instead. A file from an earlier time is wrong if there is not. *)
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

(* A path in a makefile, as a C compiler writes one. *)
let escape path =
  Path.to_string path |> String.to_seq
  |> Seq.map (function
    | (' ' | '#' | '\\') as c -> Format.asprintf "\\%c" c
    | '$' -> "$$"
    | c -> String.make 1 c)
  |> List.of_seq |> String.concat ""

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
  | Parse -> parse path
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

let options =
  let make include_paths defines verify : Driver.options =
    { include_paths; defines; verify }
  in
  Term.(const make $ Flags.include_paths $ Flags.defines $ verify)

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

let () =
  Cmd.v
    (Cmd.info "clamc"
       ~doc:"Compile one Clam module to C. `clam` builds a program.")
    Term.(
      const run $ input $ action $ options $ emitted $ reported $ role $ output
      $ file)
  |> Cmd.eval' |> exit
