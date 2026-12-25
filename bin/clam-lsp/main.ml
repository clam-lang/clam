let () =
  Logs.set_reporter (Logs.format_reporter ~app:Format.err_formatter ());
  set_binary_mode_in stdin true;
  set_binary_mode_out stdout true;
  Clam_lsp.Server.run stdin stdout
