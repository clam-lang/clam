open Cmdliner

(* Every diagnostic of the phases that run on a source text. *)
let front_end src =
  let lexed = Lexer.run src in
  let _tree, parse_diagnostics = Parser.parse_file lexed.tokens in
  lexed.diagnostics @ parse_diagnostics

let is_error (d : Source.Diagnostic.t) =
  match d.severity with Error -> true | Warning -> false

let parse path =
  match In_channel.with_open_bin path In_channel.input_all with
  | exception Sys_error message ->
      prerr_endline ("c6c: " ^ message);
      2
  | src ->
      let file = Filename.basename path in
      let diagnostics = Source.Diagnostic.sort_by_position (front_end src) in
      List.iter
        (fun d -> prerr_endline (Report.render ~color:false ~file ~src d))
        diagnostics;
      if List.exists is_error diagnostics then 2 else 0

let file = Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE")

let parse_cmd =
  Cmd.v
    (Cmd.info "parse" ~doc:"Parse FILE and print its diagnostics.")
    Term.(const parse $ file)

let () =
  exit
    (Cmd.eval'
       (Cmd.group (Cmd.info "c6c" ~doc:"The C6 compiler.") [ parse_cmd ]))
