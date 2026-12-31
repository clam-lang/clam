let show text start stop =
  Source.Diagnostic.error ~label:"here"
    (Source.Span.make (Source.Offset.of_int start) (Source.Offset.of_int stop))
    "wrong"
  |> Report.render (Report.file ~name:(Path.of_string "t.clm") text)
  |> String.split_on_char '\r' |> String.concat "<CR>" |> print_endline

let%expect_test "the last line has no newline" =
  show "int x = 1_000;" 8 13;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:9
      1 │  int x = 1_000;
        │          ^^^^^ here
    |}]

let%expect_test "the last line has a newline" =
  show "int x = 1_000;\n" 8 13;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:9
      1 │  int x = 1_000;
        │          ^^^^^ here
    |}]

let%expect_test "the last character of a file with no newline" =
  show "int x" 4 5;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:5
      1 │  int x
        │      ^ here
    |}]

let%expect_test "the end of a file with no newline" =
  show "int x" 5 5;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:6
      1 │  int x
        │       ^ here
    |}]

let%expect_test "the end of a file with a newline" =
  show "int x\n" 6 6;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:2:1
      2 │
        │  ^ here
    |}]

let%expect_test "an empty file" =
  show "" 0 0;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:1
      1 │
        │  ^ here
    |}]

let%expect_test "a file of one character" =
  show "x" 0 1;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:1
      1 │  x
        │  ^ here
    |}]

let%expect_test "a last line that ends in a character of several bytes" =
  show "x = é" 0 1;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:1
      1 │  x = é
        │  ^ here
    |}]

let%expect_test "the last character has several bytes" =
  show "x = é" 4 6;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:5
      1 │  x = é
        │      ^ here
    |}]

let%expect_test "a last line that ends in a carriage return" =
  show "int x;\r" 4 5;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:5
      1 │  int x;
        │      ^ here
    |}]

let%expect_test "the last line ends in a carriage return and a newline" =
  show "int x;\r\n" 4 5;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:5
      1 │  int x;
        │      ^ here
    |}]

let%expect_test "a span of several lines up to an end with no newline" =
  show "f(\n  x)" 1 6;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:2
      1 │    f(
        │ ╭───^
      2 │ │    x)
        │ ╰────^ here
      3 │
    |}]

let%expect_test "a span of several lines up to a newline" =
  show "f(\n  x)\n" 1 6;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:2
      1 │    f(
        │ ╭───^
      2 │ │    x)
        │ ╰────^ here
      3 │
    |}]

let%expect_test "the line before a last line with no newline" =
  show "x\ny" 0 1;
  [%expect
    {|
    error: wrong
        ┌─ t.clm:1:1
      1 │  x
        │  ^ here
    |}]
