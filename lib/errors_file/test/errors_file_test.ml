let place ?start file message : Errors_file.place =
  {
    file = Path.of_string file;
    start = Option.map Source.Offset.of_int start;
    message;
  }

let in_other_file place text = Errors_file.In_other_file { place; text }

let unprinted files =
  Fs.in_directory (Path.of_string (Filename.temp_dir "clam-errors" ""))
  @@ fun () ->
  List.iter
    (fun (name, entries) -> Errors_file.write (Path.of_string name) entries)
    files;
  Errors_file.read_unprinted
    (List.map (fun (name, _) -> Path.of_string name) files)
  |> List.iter (Format.printf "[%s]\n")

let%expect_test "an error that no step prints is there once" =
  let error = place ~start:11 "/lib.clm" "an array" in
  unprinted
    [
      ("a.errors", [ in_other_file error "error: an array\n  as a sees it\n" ]);
      ("b.errors", [ in_other_file error "error: an array\n  as b sees it\n" ]);
    ];
  [%expect {|
    [error: an array
      as a sees it
    ]
    |}]

let%expect_test "an error that the step of its file prints is left out" =
  let error = place ~start:11 "/lib.clm" "an array" in
  unprinted
    [
      ("main.errors", [ in_other_file error "error: an array\n" ]);
      ("lib.errors", [ Printed error ]);
    ];
  [%expect {| |}]

let%expect_test "errors with another place or message are others" =
  unprinted
    [
      ( "lib.errors",
        [
          Printed (place ~start:11 "/lib.clm" "an array");
          Printed (place "/lib.clm" "no main");
        ] );
      ( "main.errors",
        [
          in_other_file (place ~start:12 "/lib.clm" "an array") "another start";
          in_other_file (place "/lib.clm" "an array") "the whole file";
          in_other_file (place ~start:11 "/lib.clm" "a slice") "another message";
          in_other_file (place ~start:11 "/a.clm" "an array") "another file";
        ] );
    ];
  [%expect
    {|
    [another start]
    [the whole file]
    [another message]
    [another file]
    |}]
