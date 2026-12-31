(* `clam-lsp`: the language server, which an editor starts. What it logs goes to
   standard error, as standard output is for the messages to the editor. *)

let () =
  Logs.set_reporter (Logs.format_reporter ~app:Format.err_formatter ());
  Clam_lsp.Server.run ~input:Unix.stdin ~output:Unix.stdout
