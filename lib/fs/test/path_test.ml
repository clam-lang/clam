let show = Option.fold ~none:"none" ~some:(Format.asprintf "%a" Path.pp)

let each texts f =
  List.iter
    (fun text -> Format.printf "%S: %s@." text (f (Path.of_string text)))
    texts

let%expect_test "two ways of writing a path are equal" =
  each
    [ "a/b"; "./a//b/"; "a/./b"; ""; "./"; "/"; "//a/"; "a/../b"; ".git" ]
    Path.to_string;
  [%expect
    {|
    "a/b": a/b
    "./a//b/": a/b
    "a/./b": a/b
    "": .
    "./": .
    "/": /
    "//a/": /a
    "a/../b": a/../b
    ".git": .git
    |}]

let%expect_test "a path joins another" =
  let join a b =
    Format.printf "%a@." Path.pp Path.(join (of_string a) (of_string b))
  in
  join "a/b" "c";
  join "." "a";
  join "a" ".";
  join "/" "a";
  join "/a" "/b";
  [%expect {|
    a/b/c
    a
    a
    /a
    /b
    |}]

let%expect_test "a path has a parent" =
  each [ "a/b/c"; "a"; "/a"; "."; "/" ] (fun path -> show (Path.parent path));
  [%expect
    {|
    "a/b/c": a/b
    "a": .
    "/a": /
    ".": none
    "/": none
    |}]

let%expect_test "a path has a name" =
  each [ "a/b.ml"; "."; "/"; "a/.." ] (fun path ->
      Path.file_name path |> Option.value ~default:"none");
  [%expect
    {|
    "a/b.ml": b.ml
    ".": none
    "/": none
    "a/..": none
    |}]

let%expect_test "a name has a stem" =
  each [ "b.d/a.test.ml"; "Makefile"; "a.d/b"; ".bashrc"; "a."; "." ]
    (fun path -> Path.file_stem path |> Option.value ~default:"none");
  [%expect
    {|
    "b.d/a.test.ml": a.test
    "Makefile": Makefile
    "a.d/b": b
    ".bashrc": .bashrc
    "a.": a
    ".": none
    |}]
