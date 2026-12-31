module Uri = Linol.Lsp.Types.DocumentUri

let project = Path.of_string "/project"
let uri name = Uri.of_path (Path.to_string Path.(project / name))

let name_of uri =
  Path.relative_to ~directory:project (Path.of_string (Uri.to_path uri))
  |> Path.to_string

let show ~waited_for ~last_edited names =
  let waited_for = String.Set.of_list waited_for in
  Clam_lsp.Check_order.sort
    ~waited_for:(fun uri -> String.Set.mem (name_of uri) waited_for)
    ~last_edited:(Option.map uri last_edited)
    (List.map uri names)
  |> List.map (fun uri -> name_of uri)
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
