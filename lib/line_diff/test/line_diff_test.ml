(* Print each hunk as its span in [from], what it replaces, and its
   replacement. *)
let show ?(max_distance = 1000) from into =
  match Line_diff.hunks ~max_distance ~from ~into with
  | [] -> print_endline "no hunks"
  | hunks ->
      List.iter
        (fun ({ replaced; replacement } : Line_diff.hunk) ->
          Format.printf "%a %S -> %S@." Source.Span.pp replaced
            (Source.Span.text from replaced)
            replacement)
        hunks

let%expect_test "the same texts have no hunks" =
  show "a\nb\n" "a\nb\n";
  show "" "";
  [%expect {|
    no hunks
    no hunks
    |}]

let%expect_test "two lines apart are two hunks" =
  show "int  x;\nint y;\nint  z;\n" "int x;\nint y;\nint z;\n";
  [%expect
    {|
    0..8 "int  x;\n" -> "int x;\n"
    15..23 "int  z;\n" -> "int z;\n"
    |}]

let%expect_test "lines that change next to each other are one hunk" =
  show "a\nB\nC\nd\n" "a\nb\nc\nd\n";
  [%expect {| 2..6 "B\nC\n" -> "b\nc\n" |}]

let%expect_test "lines that are only added replace nothing" =
  show "a\nc\n" "a\nb\nc\n";
  show "a\n" "a\nb\n";
  show "b\n" "a\nb\n";
  [%expect
    {|
    2..2 "" -> "b\n"
    2..2 "" -> "b\n"
    0..0 "" -> "a\n"
    |}]

let%expect_test "lines that are removed are replaced with nothing" =
  show "a\nb\nc\n" "a\nc\n";
  [%expect {| 2..4 "b\n" -> "" |}]

let%expect_test "a missing newline at the end makes the last line differ" =
  show "a\nb" "a\nb\n";
  show "a\nb\n" "a\nb";
  [%expect {|
    2..3 "b" -> "b\n"
    2..4 "b\n" -> "b"
    |}]

let%expect_test "an empty text is replaced whole, or replaces all" =
  show "" "a\nb\n";
  show "a\nb\n" "";
  [%expect {|
    0..0 "" -> "a\nb\n"
    0..4 "a\nb\n" -> ""
    |}]

let%expect_test "a line that moves is removed and added again" =
  show "a\nb\nc\nd\n" "b\nc\nd\na\n";
  [%expect {|
    0..2 "a\n" -> ""
    8..8 "" -> "a\n"
    |}]

let%expect_test "lines that are the same between changes are kept" =
  show "x\na\ny\nb\nz\n" "X\na\nY\nb\nZ\n";
  [%expect
    {|
    0..2 "x\n" -> "X\n"
    4..6 "y\n" -> "Y\n"
    8..10 "z\n" -> "Z\n"
    |}]

let%expect_test
    "over max_distance, all between the first and last change is one hunk" =
  show ~max_distance:6 "x\na\ny\nb\nz\n" "X\na\nY\nb\nZ\n";
  show ~max_distance:5 "x\na\ny\nb\nz\n" "X\na\nY\nb\nZ\n";
  show ~max_distance:5 "k\nx\na\ny\nb\nz\nk\n" "k\nX\na\nY\nb\nZ\nk\n";
  [%expect
    {|
    0..2 "x\n" -> "X\n"
    4..6 "y\n" -> "Y\n"
    8..10 "z\n" -> "Z\n"
    0..10 "x\na\ny\nb\nz\n" -> "X\na\nY\nb\nZ\n"
    2..12 "x\na\ny\nb\nz\n" -> "X\na\nY\nb\nZ\n"
    |}]

(* [apply from hunks] is [from] with each hunk in place, or [None] if the hunks
   are not in order, or overlap or touch. *)
let apply from hunks =
  let buffer = Buffer.create (String.length from) in
  let rec go ~previous_stop (hunks : Line_diff.hunk list) =
    let position = Option.value previous_stop ~default:0 in
    match hunks with
    | [] ->
        Buffer.add_string buffer (String.drop position from);
        Some (Buffer.contents buffer)
    | { replaced = { start; stop }; replacement } :: rest -> (
        let start = Source.Offset.to_int start in
        match previous_stop with
        | Some previous_stop when start <= previous_stop -> None
        | Some _ | None ->
            Buffer.add_string buffer
              (String.slice ~start:position ~stop:start from);
            Buffer.add_string buffer replacement;
            go ~previous_stop:(Some (Source.Offset.to_int stop)) rest)
  in
  go ~previous_stop:None hunks

let%expect_test "the hunks turn any text into any other" =
  let random = Random.State.make [| 7 |] in
  let text () =
    String.concat ""
      (List.init (Random.State.int random 12) (fun _ ->
           match Random.State.int random 4 with
           | 0 -> "a\n"
           | 1 -> "b\n"
           | 2 -> "c\n"
           | _ -> "d"))
  in
  for _ = 1 to 5000 do
    let from = text () and into = text () in
    let max_distance = Random.State.int random 30 in
    match apply from (Line_diff.hunks ~max_distance ~from ~into) with
    | Some made when String.equal made into -> ()
    | Some made -> Format.printf "%S into %S made %S@." from into made
    | None -> Format.printf "%S into %S: hunks out of order@." from into
  done;
  [%expect {| |}]
