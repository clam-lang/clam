let in_files files =
  Fs.in_directory (Path.of_string (Filename.temp_dir "clam-warnings" ""))
  @@ fun () ->
  List.iter
    (fun (name, warnings) -> Warnings_file.write (Path.of_string name) warnings)
    files;
  Warnings_file.read_all (List.map (fun (name, _) -> Path.of_string name) files)
  |> List.iter (Format.printf "[%s]\n")

let%expect_test "a warning that two modules have is there once" =
  in_files
    [
      ("a.warnings", [ "only in a\n"; "in both,\non two lines\n" ]);
      ("none.warnings", []);
      ("b.warnings", [ "in both,\non two lines\n"; "only in b\n" ]);
    ];
  [%expect
    {|
    [only in a
    ]
    [in both,
    on two lines
    ]
    [only in b
    ]
    |}]
