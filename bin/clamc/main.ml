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

(* The text of each diagnostic of a file, as it is shown to people. *)
let render ({ path; text; diagnostics } : Driver.source) =
  let file = Report.file ~name:path text in
  List.map (fun d -> Report.render file d ^ "\n") diagnostics

let print sources = List.concat_map render sources |> List.iter prerr_string
let failed = 2

let fail message =
  Format.eprintf "clamc: %s@." message;
  failed

(* Runs [f], which writes the output, and gives the exit status. *)
let writing f =
  match f () with () -> 0 | exception Sys_error message -> fail message

(* Whose errors are printed. *)
type reported =
  | Every_file
  | Own_files of { errors : Path.t }
      (** the module's and its interface's. What there is in others is found
          from the file [errors]. *)

let is_own ~module_ (source : Driver.source) =
  Path.equal
    (Path.without_extension source.path)
    (Path.without_extension module_)

(* The files to print the diagnostics of, and the others. *)
let split_reported reported ~module_ sources =
  match reported with
  | Every_file -> (sources, [])
  | Own_files _ -> List.partition (is_own ~module_) sources

let errors_of ({ diagnostics; _ } as source : Driver.source) =
  {
    source with
    diagnostics = List.filter Source.Diagnostic.is_error diagnostics;
  }

let places ({ path; diagnostics; _ } : Driver.source) =
  List.map (Errors_file.place ~file:path) diagnostics

(* An error in another file is that of the step that compiles it, and is only
   needed if there is none here. *)
let error_entries ~printed ~others : Errors_file.entry list =
  match List.concat_map places (List.map errors_of printed) with
  | _ :: _ as printed ->
      List.map (fun place -> Errors_file.Printed place) printed
  | [] ->
      let in_other_file source =
        List.map2
          (fun place text -> Errors_file.In_other_file { place; text })
          (places source) (render source)
      in
      List.concat_map in_other_file (List.map errors_of others)

let remove path = if Fs.exists path then Fs.remove path

(* Prints what the driver found, and calls [f] with the output if there is one.
   The result is the exit status:

     the driver gives      printed        the file [warnings]      status
     --------------------  -------------  -----------------------  ------
     a failure             the message    is removed               2
     errors                all of them    is removed               2
     an output             nothing        gets the warnings        0
     an output that        the message    gets the warnings        2
       can't be written

   [others] gives more files with warnings, which are shown whatever [reported]
   is. With no file [warnings], they are printed also when there is an output. The
   file is removed as one from an earlier time would be wrong.

   If there are errors, [error_entries] says what is in the file of
   [Own_files]. *)
let finish ?warnings ?(others = fun _ -> []) reported path ~f result =
  let without_result () =
    Option.iter remove warnings;
    failed
  in
  match result with
  | Error message ->
      ignore (fail message);
      without_result ()
  | Ok ({ sources; output } : _ Driver.outcome) -> (
      let found, elsewhere = split_reported reported ~module_:path sources in
      match output with
      | None ->
          print found;
          (match reported with
          | Every_file -> ()
          | Own_files { errors } ->
              error_entries ~printed:found ~others:elsewhere
              |> Errors_file.write errors);
          without_result ()
      | Some output ->
          let found = found @ others output in
          writing @@ fun () ->
          (match warnings with
          | None -> print found
          | Some path -> Warnings_file.write path (List.concat_map render found));
          f output)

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
  match path with
  | None -> print_string text
  | Some path -> Fs.write_if_changed path text

(* What is made of a module. *)
type made = {
  text : string;
  functors : string option;  (** the text of the second file, if there is one *)
  extension : string;  (** that the files have: `c` *)
}

(* The two files of `main.clm` are `main.c` and `main.functors.c`. Without `-o`
   they are printed one after the other, each after its name. *)
let write_made { path = output; _ } ~module_ { text; functors; extension } =
  let beside path = Path.with_extension ("functors." ^ extension) path in
  match (output, functors) with
  | None, None -> print_string text
  | None, Some functors ->
      let print path text =
        Path.file_name path
        |> Option.iter (fun name ->
            print_string (Format.asprintf "// %s\n%s" name text))
      in
      print (Path.with_extension extension module_) text;
      print_newline ();
      print (beside module_) functors
  | Some output, functors ->
      Fs.write_if_changed output text;
      Option.iter (Fs.write_if_changed (beside output)) functors

let write_compiled output ~module_ made files =
  write_made output ~module_ made;
  match output with
  | { path = Some output; depfile = Some depfile; _ } ->
      write_depfile ~output files depfile
  | { path = None; _ } | { depfile = None; _ } -> ()

(* What a module is compiled to. *)
type emitted = C | Core

let compile options emitted reported role output path =
  let finish ?others ~f =
    finish ?warnings:output.warnings ?others reported path ~f
  in
  match emitted with
  | C ->
      Driver.compile options role path
      |> finish
           ~others:(fun ({ warnings_in_functors; _ } : Driver.compiled) ->
             warnings_in_functors)
           ~f:(fun
               ({ c; functors; warnings_in_functors = _; files } :
                 Driver.compiled)
             ->
             write_compiled output ~module_:path
               { text = c; functors; extension = "c" }
               files)
  | Core ->
      Driver.lower options path
      |> finish ~f:(fun ({ core; functors; files } : Driver.lowered) ->
          let text = Format.asprintf "%a@." Core_text.pp in
          write_compiled output ~module_:path
            {
              text = text core;
              functors = Option.map text functors;
              extension = "clmcore";
            }
            files)

(* What every program needs, whatever its modules. *)
type shared = Runtime | Header

let shared_option = function
  | Runtime -> "--runtime"
  | Header -> "--runtime-header"

let write_shared output shared =
  let text =
    match shared with Runtime -> Driver.runtime | Header -> Driver.header
  in
  writing (fun () -> write_output output text)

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

type feature =
  | Only of action
  | Verify
  | Constexpr_steps of int
  | Constexpr_depth of int

(* Of several stages the last counts. *)
let action_of features =
  features
  |> List.fold ~init:Compile (fun action -> function
    | Only stage -> stage
    | Verify | Constexpr_steps _ | Constexpr_depth _ -> action)

let features =
  Flags.features
    [
      ("syntax-only", Plain (Only Check));
      ("parse-only", Plain (Only Parse));
      ("resolve-only", Plain (Only Resolve));
      (Flags.verify, Plain Verify);
      (Flags.constexpr_steps, With_number (fun steps -> Constexpr_steps steps));
      (Flags.constexpr_depth, With_number (fun depth -> Constexpr_depth depth));
    ]
    ~docv:"FEATURE"
    ~doc:
      ("`-fsyntax-only` only reports errors, and finds all of them. \
        `-fparse-only` and `-fresolve-only` stop earlier. " ^ Flags.verify_doc
     ^ " " ^ Flags.constexpr_steps_doc ^ " " ^ Flags.constexpr_depth_doc)

let action = Term.map action_of features

let verify =
  features
  |> Term.map
       (List.exists (function
         | Verify -> true
         | Only _ | Constexpr_steps _ | Constexpr_depth _ -> false))

(* Of several limits the last counts. *)
let constexpr_steps =
  features
  |> Term.map
       (List.fold ~init:Core_eval.default_steps (fun steps -> function
         | Constexpr_steps given -> given
         | Only _ | Verify | Constexpr_depth _ -> steps))

let constexpr_depth =
  features
  |> Term.map
       (List.fold ~init:Core_eval.default_depth (fun depth -> function
         | Constexpr_depth given -> given
         | Only _ | Verify | Constexpr_steps _ -> depth))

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
  let make project_root include_paths defines verify line_directives
      constexpr_steps constexpr_depth : Driver.options =
    {
      project_root;
      include_paths;
      defines;
      header_directories = C_compiler.(header_directories (of_environment ()));
      verify;
      line_directives;
      constexpr_steps;
      constexpr_depth;
    }
  in
  Term.(
    const make $ project_root $ Flags.include_paths $ Flags.defines $ verify
    $ line_directives $ constexpr_steps $ constexpr_depth)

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
  let errors =
    Arg.(
      value
      & opt (some Flags.path) None
      & info [ "own-errors" ] ~docv:"ERRORS"
          ~doc:
            "Do not print the errors of the modules that FILE includes, for a \
             build that compiles those too. If there are errors, write to \
             $(docv) which were printed, or those of other modules if none \
             was.")
  in
  let make = function
    | None -> Every_file
    | Some errors -> Own_files { errors }
  in
  Term.(const make $ errors)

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
  exit
  @@ Trace_file.with_file_if_asked ~program:"clamc"
  @@ fun () ->
  Cmd.v
    (Cmd.info "clamc"
       ~doc:"Compile one Clam module to C. `clam` builds a program.")
    Term.(
      const run $ input $ action $ options $ emitted $ reported $ role $ output
      $ file)
  |> Cmd.eval'
