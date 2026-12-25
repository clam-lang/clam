open Cmdliner

let front_end src =
  let lexed = Lexer.run src in
  let _tree, parse_diagnostics = Parser.parse_file lexed.tokens in
  lexed.diagnostics @ parse_diagnostics

let report ({ path; text; diagnostics } : Driver.source) =
  diagnostics
  |> List.iter (fun d ->
      prerr_endline (Report.render ~color:false ~file:path ~src:text d))

let exit_status diagnostics =
  if List.exists Source.Diagnostic.is_error diagnostics then 2 else 0

let parse path =
  match In_channel.with_open_bin path In_channel.input_all with
  | exception Sys_error message ->
      Format.eprintf "c6c: %s@." message;
      2
  | src ->
      let file = Filename.basename path in
      let diagnostics = Source.Diagnostic.sort_by_position (front_end src) in
      report { path = file; text = src; diagnostics };
      exit_status diagnostics

(* Print what the driver found, and give the exit status: 2 for an error, and
   otherwise what [status] makes of the result. *)
let finish ~status = function
  | Error message ->
      Format.eprintf "c6c: %s@." message;
      2
  | Ok ({ sources; output } : _ Driver.outcome) ->
      List.iter report sources;
      Option.fold ~none:2 ~some:status output

let succeed () = 0
let resolve options path = Driver.resolve options path |> finish ~status:succeed
let check options path = Driver.check options path |> finish ~status:succeed

let build options path output =
  Driver.build options path ~output |> finish ~status:succeed

let run options path = Driver.run options path |> finish ~status:Fun.id

let each letter ~docv ~doc =
  Arg.(value & opt_all string [] & info [ letter ] ~docv ~doc)

let include_paths =
  each "I" ~docv:"DIR"
    ~doc:
      "Look for C headers in $(docv), before the directories of the C compiler."

let defines =
  each "D" ~docv:"MACRO[=VALUE]"
    ~doc:
      "Define $(docv) before every C header. The value is 1 if there is none."

let library_paths = each "L" ~docv:"DIR" ~doc:"Look for libraries in $(docv)."
let libraries = each "l" ~docv:"LIBRARY" ~doc:"Link with $(docv)."

let options ~library_paths ~libraries =
  let make include_paths defines library_paths libraries : Driver.options =
    { include_paths; defines; library_paths; libraries }
  in
  Term.(const make $ include_paths $ defines $ library_paths $ libraries)

let checking = options ~library_paths:(Term.const []) ~libraries:(Term.const [])
let linking = options ~library_paths ~libraries
let file = Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE")

let parse_cmd =
  Cmd.v
    (Cmd.info "parse" ~doc:"Parse FILE and print its diagnostics.")
    Term.(const parse $ file)

let resolve_cmd =
  Cmd.v
    (Cmd.info "resolve"
       ~doc:"Resolve the names in FILE and print its diagnostics.")
    Term.(const resolve $ checking $ file)

let check_cmd =
  Cmd.v
    (Cmd.info "check" ~doc:"Type check FILE and print its diagnostics.")
    Term.(const check $ checking $ file)

let output =
  Arg.(
    required
    & opt (some string) None
    & info [ "o" ] ~docv:"OUT" ~doc:"Write the executable to $(docv).")

let build_cmd =
  Cmd.v
    (Cmd.info "build"
       ~doc:"Build the program whose root is FILE, in debug mode.")
    Term.(const build $ linking $ file $ output)

let run_cmd =
  Cmd.v
    (Cmd.info "run"
       ~doc:
         "Build the program whose root is FILE, run it and exit as it does. If \
          a signal stops it, the exit status is 128 and the signal's number.")
    Term.(const run $ linking $ file)

let () =
  Cmd.group
    (Cmd.info "c6c" ~doc:"The C6 compiler.")
    [ parse_cmd; resolve_cmd; check_cmd; build_cmd; run_cmd ]
  |> Cmd.eval' |> exit
