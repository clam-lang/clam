open Cmdliner

let front_end src =
  let lexed = Lexer.run src in
  let _tree, parse_diagnostics = Parser.parse_file lexed.tokens in
  lexed.diagnostics @ parse_diagnostics

let report ({ path; text; diagnostics } : Driver.source) =
  diagnostics
  |> List.iter (fun d ->
      prerr_endline (Report.render ~color:false ~file:path ~src:text d))

let failed = 2

let exit_status diagnostics =
  if List.exists Source.Diagnostic.is_error diagnostics then failed else 0

let fail message =
  Format.eprintf "clamc: %s@." message;
  failed

let parse path =
  match In_channel.with_open_bin path In_channel.input_all with
  | exception Sys_error message -> fail message
  | src ->
      let file = Filename.basename path in
      let diagnostics = Source.Diagnostic.sort_by_position (front_end src) in
      report { path = file; text = src; diagnostics };
      exit_status diagnostics

(* Whose errors are printed. *)
type reported =
  | Every_file
  | Own_files  (** the module's and its interface's *)

let is_reported reported ~module_ (source : Driver.source) =
  match reported with
  | Every_file -> true
  | Own_files ->
      String.equal
        (Filename.remove_extension source.path)
        (Filename.remove_extension module_)

(* Print what the driver found, and do something with the result if there is
   one. *)
let finish reported path ~f = function
  | Error message -> fail message
  | Ok ({ sources; output } : _ Driver.outcome) -> (
      List.filter (is_reported reported ~module_:path) sources
      |> List.iter report;
      match output with
      | None -> failed
      | Some output ->
          f output;
          0)

(* A path in a makefile, as a C compiler writes one. *)
let escape path =
  String.to_seq path
  |> Seq.map (function
    | (' ' | '#' | '\\') as c -> Format.asprintf "\\%c" c
    | '$' -> "$$"
    | c -> String.make 1 c)
  |> List.of_seq |> String.concat ""

let write_depfile ~output files path =
  Out_channel.with_open_bin path (fun channel ->
      (escape output ^ ":") :: List.map escape files
      |> String.concat " \\\n  "
      |> Out_channel.output_string channel;
      Out_channel.output_char channel '\n')

type output = { path : string option; depfile : string option }

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Some text
  | exception Sys_error _ -> None

(* A file that has the text already keeps its time, so that a build knows that
   nothing which is made from it changes. *)
let write path text =
  if read path <> Some text then
    Out_channel.with_open_bin path (fun channel ->
        Out_channel.output_string channel text)

let write_output { path; _ } text =
  match path with None -> print_string text | Some path -> write path text

let compile options reported role output path =
  Driver.compile options role path
  |> finish reported path ~f:(fun ({ c; files } : Driver.compiled) ->
      write_output output c;
      match output with
      | { path = Some output; depfile = Some depfile } ->
          write_depfile ~output files depfile
      | { path = None; _ } | { depfile = None; _ } -> ())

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

let run_on path action options reported role output =
  match action with
  | Parse -> parse path
  | Resolve -> Driver.resolve options path |> finish reported path ~f:ignore
  | Check -> Driver.check options path |> finish reported path ~f:ignore
  | Compile -> compile options reported role output path

type input = Shared of shared | Module_file

let run input action options reported role output path =
  match (input, path) with
  | Shared shared, None -> write_shared output shared
  | Module_file, Some path -> run_on path action options reported role output
  | Shared shared, Some _ ->
      fail (Format.asprintf "`%s` takes no file" (shared_option shared))
  | Module_file, None -> fail "there is no file to compile"

let action =
  let stages =
    [ ("syntax-only", Check); ("parse-only", Parse); ("resolve-only", Resolve) ]
  in
  Arg.(
    value
    & opt (enum stages) Compile
    & info [ "f" ] ~docv:"STAGE"
        ~doc:
          "Only report errors: `-fsyntax-only` finds all of them, and \
           `-fparse-only` and `-fresolve-only` stop earlier."
        ~absent:"compile to C")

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
  let make include_paths defines : Driver.options =
    { include_paths; defines }
  in
  Term.(const make $ Flags.include_paths $ Flags.defines)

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
      & opt (some string) None
      & info [ "o" ] ~docv:"OUT"
          ~doc:"Write the C to $(docv), if it is not there already.")
  in
  let depfile =
    Arg.(
      value
      & opt (some string) None
      & info [ "depfile" ] ~docv:"PATH"
          ~doc:
            "Write the files that were read to $(docv), as a makefile's rule \
             (with `-o`).")
  in
  Term.(const (fun path depfile -> { path; depfile }) $ path $ depfile)

let file = Arg.(value & pos 0 (some string) None & info [] ~docv:"FILE")

let () =
  Cmd.v
    (Cmd.info "clamc"
       ~doc:"Compile one Clam module to C. `clam` builds a program.")
    Term.(
      const run $ input $ action $ options $ reported $ role $ output $ file)
  |> Cmd.eval' |> exit
