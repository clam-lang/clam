module Uri = Linol.Lsp.Types.DocumentUri

let uri name = Uri.of_path ("/project/" ^ name)

let show ~waited_for ~last_edited names =
  let waited_for = String.Set.of_list waited_for in
  Clam_lsp.Check_order.sort
    ~waited_for:(fun uri ->
      String.Set.mem (Filename.basename (Uri.to_path uri)) waited_for)
    ~last_edited:(Option.map uri last_edited)
    (List.map uri names)
  |> List.map (fun uri -> Filename.basename (Uri.to_path uri))
  |> String.concat " " |> print_endline

let files = [ "shape.clm"; "main.clm"; "other.clm" ]

let%expect_test "the file edited last comes first" =
  show ~waited_for:[] ~last_edited:(Some "main.clm") files;
  [%expect {| main.clm other.clm shape.clm |}]

let%expect_test "a file that a request waits for comes before the one edited" =
  show ~waited_for:[ "other.clm" ] ~last_edited:(Some "main.clm") files;
  [%expect {| other.clm main.clm shape.clm |}]

let%expect_test "files that requests wait for are in the order of their URIs" =
  show
    ~waited_for:[ "shape.clm"; "main.clm" ]
    ~last_edited:(Some "other.clm") files;
  [%expect {| main.clm shape.clm other.clm |}]
