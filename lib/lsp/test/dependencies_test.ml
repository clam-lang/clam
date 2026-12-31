module Uri = Linol.Lsp.Types.DocumentUri

let project = Path.of_string "/project"
let uri name = Uri.of_path (Path.to_string Path.(project / name))

let name_of uri =
  Path.relative_to ~directory:project (Path.of_string (Uri.to_path uri))
  |> Path.to_string

let path name = Path.(project / name)
let only names = Clam_lsp.Document.Only (Path.Set.of_list (List.map path names))

let show_readers dependencies name =
  Clam_lsp.Dependencies.readers dependencies (path name)
  |> List.map (fun uri -> name_of uri)
  |> String.concat " "
  |> Format.printf "%s: %s@." name

let main_and_notes =
  Clam_lsp.Dependencies.(
    record
      (record empty (uri "main.clm")
         (only [ "main.clm"; "shape.clmi"; "stdio.h" ]))
      (uri "notes.clm") (only [ "notes.clm" ]))

let%expect_test "a file is read by the open files whose check read it" =
  List.iter
    (show_readers main_and_notes)
    [ "shape.clmi"; "main.clm"; "notes.clm"; "stdio.h"; "shape.clm" ];
  [%expect
    {|
    shape.clmi: main.clm
    main.clm: main.clm
    notes.clm: notes.clm
    stdio.h: main.clm
    shape.clm:
    |}]

let%expect_test "a new check replaces the edges of the one before" =
  let dependencies =
    Clam_lsp.Dependencies.record main_and_notes (uri "main.clm")
      (only [ "main.clm"; "shape.clm" ])
  in
  List.iter (show_readers dependencies) [ "shape.clmi"; "shape.clm" ];
  [%expect {|
    shape.clmi:
    shape.clm: main.clm
    |}]

let%expect_test "a file whose check failed reads every file" =
  let dependencies =
    Clam_lsp.Dependencies.record main_and_notes (uri "notes.clm") Any
  in
  List.iter (show_readers dependencies) [ "shape.clmi"; "other.clm" ];
  [%expect
    {|
    shape.clmi: main.clm notes.clm
    other.clm: notes.clm
    |}]

let%expect_test "a closed file reads nothing" =
  let dependencies =
    Clam_lsp.Dependencies.forget main_and_notes (uri "main.clm")
  in
  List.iter (show_readers dependencies) [ "shape.clmi"; "main.clm" ];
  [%expect {|
    shape.clmi:
    main.clm:
    |}]
