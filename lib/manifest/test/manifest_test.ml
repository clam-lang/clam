let show text =
  match Manifest.parse text with
  | Ok manifest -> print_string (Manifest.print manifest)
  | Error error -> Format.printf "%a@." Manifest.pp_error error

let%expect_test "a name" =
  show {|[package]
name = "hello-2_x"
|};
  [%expect {|
    [package]
    name = "hello-2_x"
    |}]

let%expect_test "an inline table" =
  show {|package = { name = "hello" }
|};
  [%expect {|
    [package]
    name = "hello"
    |}]

let%expect_test "nothing" =
  show {||};
  [%expect {| missing key `package` |}]

let%expect_test "no name" =
  show {|[package]
|};
  [%expect {| missing key `package.name` |}]

let%expect_test "an unknown table" =
  show {|[package]
name = "a"
[dependencies]
|};
  [%expect {| unknown key `dependencies` |}]

let%expect_test "an unknown key" =
  show {|[package]
name = "a"
version = "1"
|};
  [%expect {| unknown key `package.version` |}]

let%expect_test "a name that is a number" =
  show {|[package]
name = 1
|};
  [%expect {| expected `package.name` to be a string |}]

let%expect_test "a package that is a string" =
  show {|package = "a"
|};
  [%expect {| expected `package` to be a table |}]

let%expect_test "an empty name" =
  show {|[package]
name = ""
|};
  [%expect
    {|
    invalid `package.name`: ``
        = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
    |}]

let%expect_test "a name with a slash" =
  show {|[package]
name = "a/b"
|};
  [%expect
    {|
    invalid `package.name`: `a/b`
        = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
    |}]

let%expect_test "a name that starts with a digit" =
  show {|[package]
name = "2048"
|};
  [%expect
    {|
    invalid `package.name`: `2048`
        = note: a name starts with a letter, and has only letters, digits, `-`, and `_`
    |}]

let%expect_test "a syntax error" =
  show {|[package]
name = 
|};
  [%expect
    {| invalid syntax (no specific message for this error), at line 2, column 8 |}]

let%expect_test "a key given twice" =
  show {|[package]
name = "a"
name = "b"
|};
  [%expect
    {| duplicate key "name" overrides a value of type string with a value of type string |}]

let%expect_test "a table given twice" =
  show {|[package]
name = "a"
[package]
name = "b"
|};
  [%expect {| table [package] is defined more than once |}]

let%expect_test "a number that is too large" =
  show {|[package]
name = 99999999999999999999999
|};
  [%expect {| a number is too large |}]
