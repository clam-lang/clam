open Cmdliner

let front_end src =
  let lexed = Lexer.run src in
  let _tree, parse_diagnostics = Parser.parse_file lexed.tokens in
  lexed.diagnostics @ parse_diagnostics

let is_error (d : Source.Diagnostic.t) =
  match d.severity with Error -> true | Warning -> false

let report ({ path; text; diagnostics } : Driver.source) =
  diagnostics
  |> List.iter (fun d ->
      prerr_endline (Report.render ~color:false ~file:path ~src:text d))

let exit_status diagnostics = if List.exists is_error diagnostics then 2 else 0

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

let resolve path =
  match Driver.resolve path with
  | Error message ->
      Format.eprintf "c6c: %s@." message;
      2
  | Ok sources ->
      List.iter report sources;
      sources
      |> List.concat_map (fun (s : Driver.source) -> s.diagnostics)
      |> exit_status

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

let () =
  Cmd.group (Cmd.info "c6c" ~doc:"The C6 compiler.") [ parse_cmd; resolve_cmd ]
  |> Cmd.eval' |> exit
