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

let%expect_test "a name has an extension" =
  let names = [ "a.d/a.test.ml"; "a.d/b"; ".bashrc"; "a."; "."; "/a.ml" ] in
  each names (fun path -> Path.extension path |> Option.value ~default:"none");
  [%expect
    {|
    "a.d/a.test.ml": ml
    "a.d/b": none
    ".bashrc": none
    "a.":
    ".": none
    "/a.ml": ml
    |}];
  each names (fun path -> Path.with_extension "c" path |> Path.to_string);
  [%expect
    {|
    "a.d/a.test.ml": a.d/a.test.c
    "a.d/b": a.d/b.c
    ".bashrc": .bashrc.c
    "a.": a.c
    ".": .
    "/a.ml": /a.c
    |}];
  each names (fun path -> Path.without_extension path |> Path.to_string);
  [%expect
    {|
    "a.d/a.test.ml": a.d/a.test
    "a.d/b": a.d/b
    ".bashrc": .bashrc
    "a.": a
    ".": .
    "/a.ml": /a
    |}]

let%expect_test "a prefix is whole components" =
  let strip prefix text =
    Path.(strip_prefix ~prefix:(of_string prefix) (of_string text))
    |> show |> print_endline
  in
  strip "/a" "/a/b/c";
  strip "a" "a";
  strip "." "a/b";
  strip "/" "/a";
  [%expect {|
    b/c
    .
    a/b
    a
    |}];
  strip "/a" "/ab/c";
  strip "a/b" "a";
  strip "." "/a";
  [%expect {|
    none
    none
    none
    |}]

let%expect_test "a path as it is written from a directory" =
  let show directory path =
    Format.printf "%a@." Path.pp
      (Path.relative_to ~directory:(Path.of_string directory)
         (Path.of_string path))
  in
  show "/src/app" "/src/app/lib/a";
  show "/src/app" "/src/std/io";
  show "/src/app" "/src/application/a";
  show "/src/app" "/src/app";
  show "/src/app" "/";
  show "/" "/src/a";
  [%expect
    {|
    lib/a
    ../std/io
    ../application/a
    .
    ../..
    src/a
    |}]
