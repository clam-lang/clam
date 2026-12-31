let call name arguments =
  let arguments =
    arguments
    |> List.mapi (fun i argument ->
        if i = 0 then argument
        else Doc.concat [ Doc.text ","; Doc.line; argument ])
  in
  Doc.group
    (Doc.concat
       [
         Doc.text (name ^ "(");
         Doc.nest (Doc.concat (Doc.softline :: arguments));
         Doc.softline;
         Doc.text ")";
       ])

(* A tab is shown as <TAB>, so that the expected output shows it. *)
let print_with ~width ~indentation doc =
  Doc.render ~width ~indentation doc
  |> String.split_on_char '\t' |> String.concat "<TAB>" |> print_string

let print ~width doc =
  print_with ~width:(Columns width) ~indentation:(Spaces 4) doc

let%expect_test "a group that fits exactly, and one that does not" =
  let doc = call "f" [ Doc.text "first"; Doc.text "second" ] in
  print ~width:16 doc;
  print ~width:15 doc;
  [%expect
    {|
    f(first, second)
    f(
        first,
        second
    )
    |}]

let%expect_test "the outer group breaks first" =
  call "f" [ call "g" [ Doc.text "a"; Doc.text "b" ]; Doc.text "c" ]
  |> print ~width:12;
  [%expect {|
    f(
        g(a, b),
        c
    )
    |}]

let%expect_test "what follows a group has to fit too" =
  let doc = Doc.concat [ call "f" [ Doc.text "a" ]; Doc.text ";" ] in
  print ~width:5 doc;
  print ~width:4 doc;
  [%expect {|
    f(a);
    f(
        a
    );
    |}]

let%expect_test
    "a line comment does not count, and breaks what goes on after it" =
  let comment = Doc.concat [ Doc.space; Doc.line_comment "// a long one" ] in
  Doc.concat [ call "f" [ Doc.text "a" ]; Doc.text ";"; comment ]
  |> print ~width:6;
  call "f" [ Doc.concat [ Doc.text "a"; comment ]; Doc.text "b" ]
  |> print ~width:80;
  Doc.concat [ Doc.text "a"; comment; Doc.space; Doc.text "b" ]
  |> print ~width:80;
  [%expect
    {|
    f(a); // a long one
    f(
        a // a long one
        ,
        b
    )
    a // a long one
    b
    |}]

let%expect_test "newlines next to each other are one" =
  Doc.concat
    [
      Doc.hardline;
      Doc.text "a";
      Doc.space;
      Doc.hardline;
      Doc.or_blank_line Doc.hardline;
      Doc.nest (Doc.concat [ Doc.hardline; Doc.text "b" ]);
      Doc.hardline;
    ]
  |> print ~width:80;
  [%expect {|
    a

        b
    |}]

let%expect_test "a level of indentation is spaces or a tab" =
  let doc =
    call "f" [ call "g" [ Doc.text "a"; Doc.text "b" ]; Doc.text "c" ]
  in
  print_with ~width:(Columns 12) ~indentation:(Spaces 2) doc;
  print_with ~width:(Columns 12) ~indentation:(Tabs 4) doc;
  [%expect
    {|
    f(
      g(a, b),
      c
    )
    f(
    <TAB>g(a, b),
    <TAB>c
    )
    |}]

let%expect_test "a tab counts as its width, so a wide one breaks a group sooner"
    =
  let doc =
    call "f" [ call "g" [ Doc.text "a"; Doc.text "b" ]; Doc.text "c" ]
  in
  print_with ~width:(Columns 12) ~indentation:(Spaces 4) doc;
  print_with ~width:(Columns 12) ~indentation:(Tabs 8) doc;
  [%expect
    {|
    f(
        g(a, b),
        c
    )
    f(
    <TAB>g(
    <TAB><TAB>a,
    <TAB><TAB>b
    <TAB>),
    <TAB>c
    )
    |}]

let%expect_test "with no limit, a group without a newline stays on one line" =
  let arguments =
    List.init 30 (fun i -> Doc.text (Printf.sprintf "argument%d" i))
  in
  call "f" arguments |> print_with ~width:Unbounded ~indentation:(Spaces 4);
  [%expect
    {| f(argument0, argument1, argument2, argument3, argument4, argument5, argument6, argument7, argument8, argument9, argument10, argument11, argument12, argument13, argument14, argument15, argument16, argument17, argument18, argument19, argument20, argument21, argument22, argument23, argument24, argument25, argument26, argument27, argument28, argument29) |}]
