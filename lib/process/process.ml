type program = At of Path.t | On_path of string
type outcome = Exited of int | Killed_by of Sys.signal
type errors = Shown | Hidden

let find_on_path name =
  Sys.getenv_opt "PATH" |> Option.value ~default:"" |> String.split_on_char ':'
  |> List.map (fun directory -> Path.(of_string directory / name))
  |> List.find_opt Fs.is_executable

(* The system looks for a name with no slash on the `PATH`. *)
let command = function
  | On_path name -> name
  | At path ->
      let text = Path.to_string path in
      if String.contains text '/' then text else Format.asprintf "./%s" text

type streams = {
  input : Unix.file_descr;
  output : Unix.file_descr;
  errors : Unix.file_descr;
}

let own_streams =
  { input = Unix.stdin; output = Unix.stdout; errors = Unix.stderr }

let start ?(environment = Unix.environment ()) program arguments
    { input; output; errors } =
  let command = command program in
  Unix.create_process_env command
    (Array.of_list (command :: arguments))
    environment input output errors

let wait pid =
  match Unix.waitpid [] pid with
  | _, WEXITED status -> Exited status
  | _, WSIGNALED signal -> Killed_by signal
  | _, WSTOPPED _ -> failwith "a program that is stopped has not ended"

let closing descriptor f =
  Fun.protect ~finally:(fun () -> Unix.close descriptor) @@ fun () ->
  f descriptor

let with_null f = closing (Unix.openfile "/dev/null" [ O_RDWR; O_CLOEXEC ] 0) f

(* What [read] makes of what the program that [start] starts writes. *)
let reading start read =
  let from_program, to_us = Unix.pipe ~cloexec:true () in
  let channel = Unix.in_channel_of_descr from_program in
  let pid, result =
    Fun.protect ~finally:(fun () -> In_channel.close channel) @@ fun () ->
    let pid = closing to_us start in
    (pid, read channel)
  in
  (result, wait pid)

let run program arguments = start program arguments own_streams |> wait

let run_quietly program arguments ~errors =
  with_null @@ fun null ->
  let errors = match errors with Shown -> Unix.stderr | Hidden -> null in
  start program arguments { input = null; output = null; errors } |> wait

let fold_lines program arguments ~init ~f =
  reading
    (fun pipe ->
      start program arguments { own_streams with output = pipe; errors = pipe })
    (In_channel.fold_lines f init)

let environment_with set =
  let names = String.Set.of_list (List.map (fun (name, _) -> name) set) in
  let is_set variable =
    match String.index_opt variable '=' with
    | Some equals -> String.Set.mem (String.take equals variable) names
    | None -> false
  in
  let kept =
    Unix.environment () |> Array.to_list
    |> List.filter (fun variable -> not (is_set variable))
  in
  List.map (fun (name, value) -> Format.asprintf "%s=%s" name value) set @ kept
  |> Array.of_list

let read_errors program arguments ~set =
  with_null @@ fun null ->
  reading
    (fun pipe ->
      start program arguments ~environment:(environment_with set)
        { input = null; output = null; errors = pipe })
    In_channel.input_all
