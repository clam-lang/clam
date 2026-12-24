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
let resolve path = Driver.resolve path |> finish ~status:succeed
let check path = Driver.check path |> finish ~status:succeed
let file = Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE")

let parse_cmd =
  Cmd.v
    (Cmd.info "parse" ~doc:"Parse FILE and print its diagnostics.")
    Term.(const parse $ file)

let resolve_cmd =
  Cmd.v
    (Cmd.info "resolve"
       ~doc:"Resolve the names in FILE and print its diagnostics.")
    Term.(const resolve $ file)

let check_cmd =
  Cmd.v
    (Cmd.info "check" ~doc:"Type check FILE and print its diagnostics.")
    Term.(const check $ file)

let () =
  Cmd.group
    (Cmd.info "c6c" ~doc:"The C6 compiler.")
    [ parse_cmd; resolve_cmd; check_cmd ]
  |> Cmd.eval' |> exit
