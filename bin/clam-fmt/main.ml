(* `clam-fmt`: formats files of Clam.

     clam-fmt main.clm            writes the file, if that changes it
     clam-fmt --check main.clm    only names it, if it is not formatted
     clam-fmt < main.clm          prints it formatted

   It exits with 0, with 1 if `--check` found a file that is not formatted, and
   with 2 if a file has a syntax error or cannot be read or written. *)

open Cmdliner

type mode = Write | Check
type outcome = Formatted | Not_formatted | Failed

let exit_code = function Formatted -> 0 | Not_formatted -> 1 | Failed -> 2
let worst a b = if exit_code a >= exit_code b then a else b

let print_errors path text errors =
  let file = Report.file ~name:path text in
  errors |> List.iter (fun error -> prerr_endline (Report.render file error))

let format_text mode path text =
  match (Formatter.format text, mode) with
  | Error errors, _ ->
      print_errors path text errors;
      Failed
  | Ok formatted, _ when formatted = text -> Formatted
  | Ok formatted, Write ->
      Fs.replace path formatted;
      Formatted
  | Ok _, Check ->
      Format.printf "%a@." Path.pp path;
      Not_formatted

(* The message of a [Sys_error] has the path in it only for some errors. *)
let report_failure path message =
  let path = Path.to_string path in
  if String.starts_with ~prefix:(path ^ ":") message then
    Format.eprintf "clam-fmt: %s@." message
  else Format.eprintf "clam-fmt: %s: %s@." path message

let format_file mode path =
  match Fs.read path |> format_text mode path with
  | outcome -> outcome
  | exception Sys_error message ->
      report_failure path message;
      Failed
  | exception Unix.Unix_error (error, _, _) ->
      report_failure path (Unix.error_message error);
      Failed

let format_input mode =
  let text = In_channel.input_all stdin in
  match (Formatter.format text, mode) with
  | Error errors, _ ->
      print_errors (Path.of_string "<stdin>") text errors;
      Failed
  | Ok formatted, Write ->
      print_string formatted;
      Formatted
  | Ok formatted, Check -> if formatted = text then Formatted else Not_formatted

let run mode paths =
  (match paths with
    | [] -> format_input mode
    | paths ->
        paths |> List.map (format_file mode) |> List.fold ~init:Formatted worst)
  |> exit_code

let mode =
  Arg.(
    value
    & vflag Write
        [
          ( Check,
            info [ "check" ]
              ~doc:
                "Write nothing. Print the name of each file that is not \
                 formatted, and exit with 1 if there is one." );
        ])

let files =
  Arg.(
    value & pos_all Flags.path []
    & info [] ~docv:"FILE"
        ~doc:
          "A file to format in place. With none, standard input is formatted \
           to standard output.")

let () =
  Cmd.v
    (Cmd.info "clam-fmt" ~doc:"Format files of Clam.")
    Term.(const run $ mode $ files)
  |> Cmd.eval' |> exit
