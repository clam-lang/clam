(* `clam-scip`: writes an index of SCIP of the Clam modules in a directory.

     clam-scip                      the modules under the current directory, in
                                    index.scip
     clam-scip --output out.scip src

   The paths in the index are from the directory. It skips the directories whose
   names start with `.` or `_`, as the language server does. It names on
   standard error each file that could not be checked, which has a document
   with no names, and each that is a symbolic link to a file outside the
   directory, which has none.

   It exits with 0, with 1 if it cannot write the index, and with 124 if the
   arguments are wrong, as Cmdliner does. *)

open Cmdliner

let write ~root ~output =
  let workspace =
    Semantic.Workspace.make
      ~header_directories:C_compiler.(header_directories (of_environment ()))
      ~header_cache:(C_headers.Cache.create ())
      ~interface_store:(Interface_artifact.Store.create ())
      ~folders:[ root ] ~analysed:[] []
  in
  let { index; outside_root; not_checked } : Scip_index.outcome =
    Scip_index.index ~root workspace
  in
  List.iter
    (fun (path, failure) ->
      Format.eprintf "clam-scip: %a could not be checked: %s@." Path.pp path
        failure)
    not_checked;
  List.iter
    (fun path ->
      Format.eprintf
        "clam-scip: %a is left out, as it is a link to a file outside %a@."
        Path.pp path Path.pp root)
    outside_root;
  match Fs.write output (Scip_index.encode index) with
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
