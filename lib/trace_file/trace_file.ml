let with_file_if_asked ~program f =
  match Sys.getenv_opt "CLAM_TRACE" with
  | None | Some "" -> f ()
  | Some directory ->
      let directory = Path.of_string directory in
      Fs.make_directory directory;
      let name = Format.asprintf "%s-%d.json" program (Unix.getpid ()) in
      let file = Path.(to_string (directory / name)) in
      Trace_tef.with_setup ~out:(`File file) () f
