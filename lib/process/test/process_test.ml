open Process

let sh script = [ "-c"; script ]

let print_outcome = function
  | Exited status -> Format.printf "exited with %d@." status
  | Killed_by signal ->
      Format.printf "killed by %s@."
        (if signal = Sys.sigterm then "SIGTERM" else "another signal")

let%expect_test "how a program ended" =
  let run script = Process.run (On_path "sh") (sh script) |> print_outcome in
  run "exit 0";
  run "exit 7";
  run "kill -TERM $$";
  [%expect {|
    exited with 0
    exited with 7
    killed by SIGTERM
    |}]

let%expect_test "output and errors are read together, line by line" =
  let lines, outcome =
    Process.fold_lines (On_path "sh")
      (sh "echo one; echo two >&2; printf three; exit 3") ~init:[]
      ~f:(fun lines line -> line :: lines)
  in
  List.rev lines |> List.iter print_endline;
  print_outcome outcome;
  [%expect {|
    one
    two
    three
    exited with 3
    |}]

let%expect_test "only the errors are read, with a variable replaced" =
  let errors, outcome =
    Process.read_errors (On_path "sh")
      (sh "echo output; echo $LC_ALL >&2; env | grep -c ^LC_ALL= >&2")
      ~set:[ ("LC_ALL", "C") ]
  in
  print_string errors;
  print_outcome outcome;
  [%expect {|
    C
    1
    exited with 0
    |}]

let%expect_test "what is run quietly has no input, and its errors can be hidden"
    =
  Process.run_quietly (On_path "sh")
    (sh "cat; echo output; echo error >&2")
    ~errors:Hidden
  |> print_outcome;
  [%expect {| exited with 0 |}]

let%expect_test "a path with no slash is not looked for on the PATH" =
  (match Process.run (At (Path.of_string "sh")) (sh "exit 0") with
  | outcome -> print_outcome outcome
  | exception Unix.Unix_error (error, _, _) ->
      print_endline (Unix.error_message error));
  [%expect {| No such file or directory |}]

let%expect_test "a program that is on no PATH" =
  print_endline
    (match Process.find_on_path "no-such-program-of-clam" with
    | Some path -> Path.to_string path
    | None -> "not found");
  [%expect {| not found |}]
