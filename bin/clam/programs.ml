let find name =
  Sys.getenv_opt "PATH" |> Option.value ~default:"" |> String.split_on_char ':'
  |> List.map (fun directory -> Path.(of_string directory / name))
  |> List.find_opt Fs.is_executable

(* The system looks for a name with no slash on the `PATH`. *)
let command path =
  let text = Path.to_string path in
  if String.contains text '/' then text else Format.asprintf "./%s" text

let start path args ~stdin ~stdout ~stderr =
  let command = command path in
  Unix.create_process command
    (Array.of_list (command :: args))
    stdin stdout stderr
