(* `clam-scip`: writes an index of SCIP of the Clam modules in a directory.

     clam-scip                      the modules under the current directory, in
                                    index.scip
     clam-scip --output out.scip src

   The paths in the index are from the directory. It skips the directories whose
   names start with `.` or `_`, as the language server does. It exits with 0,
   and with 1 if it cannot write the index. *)

open Cmdliner

let write ~root ~output =
  let workspace =
    Semantic.Workspace.make
      ~header_cache:(C_headers.Cache.create ())
      ~folders:[ root ] ~analysed:[] []
  in
  match
    Fs.write output (Scip_index.encode (Scip_index.index ~root workspace))
  with
  | () -> 0
  | exception Sys_error message ->
      Format.eprintf "clam-scip: %s@." message;
      1
  | exception Unix.Unix_error (error, _, _) ->
      Format.eprintf "clam-scip: %a: %s@." Path.pp output
        (Unix.error_message error);
      1

let root =
  Arg.(
    value & pos 0 dir "."
    & info [] ~docv:"DIRECTORY"
        ~doc:"The directory of the modules, which the paths are from.")

let output =
  Arg.(
    value & opt string "index.scip"
    & info [ "o"; "output" ] ~docv:"FILE" ~doc:"Where to write the index.")

let () =
  Logs.set_reporter (Logs.format_reporter ~app:Format.err_formatter ());
  Cmd.v
    (Cmd.info "clam-scip" ~doc:"Write an index of SCIP of Clam modules.")
    Term.(
      const (fun root output ->
          write ~root:(Path.of_string root) ~output:(Path.of_string output))
      $ root $ output)
  |> Cmd.eval' |> exit
