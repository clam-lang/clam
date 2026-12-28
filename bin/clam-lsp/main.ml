(* `clam-lsp`: the language server, which an editor starts. What it logs goes to
   standard error, as standard output is for the messages to the editor. *)

let () =
  Logs.set_reporter (Logs.format_reporter ~app:Format.err_formatter ());
  set_binary_mode_in stdin true;
  set_binary_mode_out stdout true;
  Clam_lsp.Server.run stdin stdout
