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

let print ~width doc = print_string (Doc.render ~width doc)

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
