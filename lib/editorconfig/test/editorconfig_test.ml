let show (properties : Editorconfig.t) =
  let columns = function None -> "-" | Some n -> string_of_int n in
  Format.printf
    "indent_style %s, indent_size %s, tab_width %s, max_line_length %s@."
    (match properties.indent_style with
    | None -> "-"
    | Some Tab -> "tab"
    | Some Space -> "space")
    (columns properties.indent_size)
    (columns properties.tab_width)
    (match properties.max_line_length with
    | None -> "-"
    | Some Off -> "off"
    | Some (Columns n) -> string_of_int n)

(* [lookup files path] shows the properties of [path] from [files], each a
   directory and the text of its `.editorconfig`, the outermost first. *)
let lookup files path =
  let files =
    List.map
      (fun (directory, text) ->
        Editorconfig.parse ~directory:(Path.of_string directory) text)
      files
  in
  show (Editorconfig.properties files (Path.of_string path))

(* [matches glob path] is whether the section [glob] in [/p/.editorconfig] is
   for [path], which is from [/p]. *)
let matches glob path =
  let file =
    Editorconfig.parse ~directory:(Path.of_string "/p")
      (Printf.sprintf "[%s]\nindent_size = 1\n" glob)
  in
  let properties =
    Editorconfig.properties [ file ] (Path.of_string ("/p/" ^ path))
  in
  Option.is_some properties.indent_size

let matching glob paths =
  List.iter
    (fun path ->
      Format.printf "%-12s %s@." path
        (if matches glob path then "yes" else "no"))
    paths

let%expect_test "the properties of a section" =
  lookup
    [
      ( "/p",
        {|[*.clm]
indent_style = space
indent_size = 2
tab_width = 8
max_line_length = 100
|}
      );
    ]
    "/p/a.clm";
  [%expect
    {| indent_style space, indent_size 2, tab_width 8, max_line_length 100 |}]

let%expect_test "no section matches" =
  lookup [ ("/p", {|[*.c]
indent_size = 2
|}) ] "/p/a.clm";
  [%expect {| indent_style -, indent_size -, tab_width -, max_line_length - |}]

let%expect_test
    "comments, blank lines, spaces, case and lines that mean nothing" =
  lookup
    [
      ( "/p",
        "# a comment\n\
         ; another\n\n\
        \  [*.clm]  \r\n\
         \tINDENT_STYLE\t=  Tab \r\n\
         not a pair\n\
         ; indent_size = 3\n\
         Max_Line_Length = OFF\n\
         indent_size = 4 # not a comment\n" );
    ]
    "/p/a.clm";
  [%expect
    {| indent_style tab, indent_size -, tab_width -, max_line_length off |}]

let%expect_test "a pair in the preamble is for no file" =
  lookup [ ("/p", {|indent_size = 2
[*]
|}) ] "/p/a.clm";
  [%expect {| indent_style -, indent_size -, tab_width -, max_line_length - |}]

let%expect_test "invalid values are absent, and replace a valid one" =
  lookup
    [
      ( "/p",
        {|[*]
indent_style = spaces
indent_size = 4
tab_width = 0
max_line_length = 80
[*.clm]
indent_size = four
max_line_length = 0x50
|}
      );
    ]
    "/p/a.clm";
  [%expect {| indent_style -, indent_size -, tab_width -, max_line_length - |}]

let%expect_test "a later section wins" =
  lookup
    [
      ( "/p",
        {|[*]
indent_size = 4
max_line_length = 80
[*.clm]
indent_size = 2
[*.c]
max_line_length = 120
|}
      );
    ]
    "/p/a.clm";
  [%expect {| indent_style -, indent_size 2, tab_width 2, max_line_length 80 |}]

let%expect_test "unset takes away what a section before set" =
  lookup
    [
      ("/p", {|[*]
indent_size = 4
tab_width = 8
[*.clm]
indent_size = UNSET
|});
    ]
    "/p/a.clm";
  [%expect {| indent_style -, indent_size -, tab_width 8, max_line_length - |}]

let%expect_test "unset and then set again" =
  lookup
    [ ("/p", {|[*]
indent_size = 4
indent_size = unset
indent_size = 3
|}) ]
    "/p/a.clm";
  [%expect {| indent_style -, indent_size 3, tab_width 3, max_line_length - |}]

let%expect_test "indent_size = tab is the tab_width" =
  lookup [ ("/p", {|[*]
indent_size = tab
tab_width = 4
|}) ] "/p/a.clm";
  [%expect {| indent_style -, indent_size 4, tab_width 4, max_line_length - |}];
  lookup [ ("/p", {|[*]
indent_size = tab
|}) ] "/p/a.clm";
  [%expect {| indent_style -, indent_size -, tab_width -, max_line_length - |}]

let%expect_test "indent_style = tab with no indent_size indents by a tab" =
  lookup [ ("/p", {|[*]
indent_style = tab
tab_width = 8
|}) ] "/p/a.clm";
  [%expect
    {| indent_style tab, indent_size 8, tab_width 8, max_line_length - |}];
  lookup [ ("/p", {|[*]
indent_style = tab
indent_size = 4
|}) ] "/p/a.clm";
  [%expect
    {| indent_style tab, indent_size 4, tab_width 4, max_line_length - |}]

let%expect_test "a closer file wins, section by section" =
  lookup
    [
      ("/p", {|[*]
indent_size = 4
max_line_length = 80
|});
      ("/p/lib", {|[*.clm]
indent_size = 2
|});
    ]
    "/p/lib/a.clm";
  [%expect {| indent_style -, indent_size 2, tab_width 2, max_line_length 80 |}]

let%expect_test "a file says nothing about what is not below its directory" =
  lookup
    [ ("/p/lib", {|[*]
indent_size = 2
|}); ("/q", {|[*]
indent_size = 3
|}) ]
    "/p/a.clm";
  [%expect {| indent_style -, indent_size -, tab_width -, max_line_length - |}]

let%expect_test "a glob with no slash is for any depth" =
  matching "*.clm" [ "a.clm"; "lib/a.clm"; "x/y/a.clm"; "a.clmi"; "a.clm/b" ];
  [%expect
    {|
    a.clm        yes
    lib/a.clm    yes
    x/y/a.clm    yes
    a.clmi       no
    a.clm/b      no
    |}]

let%expect_test "a glob with a slash is from the directory of the file" =
  matching "lib/*.clm" [ "lib/a.clm"; "a.clm"; "x/lib/a.clm"; "lib/x/a.clm" ];
  [%expect
    {|
    lib/a.clm    yes
    a.clm        no
    x/lib/a.clm  no
    lib/x/a.clm  no
    |}];
  matching "/lib/*.clm" [ "lib/a.clm"; "x/lib/a.clm" ];
  [%expect {|
    lib/a.clm    yes
    x/lib/a.clm  no
    |}];
  matching "/a.clm" [ "a.clm"; "lib/a.clm" ];
  [%expect {|
    a.clm        yes
    lib/a.clm    no
    |}]

let%expect_test "a glob that ends with a slash is for no file" =
  matching "lib/" [ "lib"; "lib/a.clm" ];
  [%expect {|
    lib          no
    lib/a.clm    no
    |}]

let%expect_test "** crosses a slash only at the start of a glob" =
  matching "**/a.clm" [ "x/a.clm"; "x/y/a.clm"; "a.clm" ];
  matching "lib/**/*.clm"
    [ "lib/x/a.clm"; "lib/a.clm"; "lib/x/y/a.clm"; "lib/.x/a.clm" ];
  [%expect
    {|
    x/a.clm      yes
    x/y/a.clm    yes
    a.clm        no
    lib/x/a.clm  yes
    lib/a.clm    no
    lib/x/y/a.clm no
    lib/.x/a.clm no
    |}]

let%expect_test "? is one character, not a slash" =
  matching "a?.clm" [ "ab.clm"; "a.clm"; "abc.clm" ];
  matching "x?y" [ "x/y"; "xzy" ];
  [%expect
    {|
    ab.clm       yes
    a.clm        no
    abc.clm      no
    x/y          no
    xzy          yes
    |}]

let%expect_test "brackets" =
  matching "[ab].clm" [ "a.clm"; "b.clm"; "c.clm" ];
  matching "[!ab].clm" [ "a.clm"; "c.clm" ];
  matching "[*{]" [ "*"; "{"; "a" ];
  matching "x[!a]y" [ "x/y"; "xby" ];
  [%expect
    {|
    a.clm        yes
    b.clm        yes
    c.clm        no
    a.clm        no
    c.clm        yes
    *            yes
    {            yes
    a            no
    x/y          no
    xby          yes
    |}]

let%expect_test "braces" =
  matching "{a,b}.clm" [ "a.clm"; "b.clm"; "c.clm"; "x/b.clm" ];
  matching "{a,lib/b}.clm" [ "a.clm"; "lib/b.clm"; "x/a.clm" ];
  matching "{a,{b,c}d}" [ "a"; "bd"; "cd"; "d" ];
  matching "{,x}y" [ "y"; "xy" ];
  matching "\\{a,b\\}" [ "{a,b}"; "a" ];
  matching "{a\\,b,c}" [ "a,b"; "c"; "a" ];
  [%expect
    {|
    a.clm        yes
    b.clm        yes
    c.clm        no
    x/b.clm      yes
    a.clm        yes
    lib/b.clm    yes
    x/a.clm      no
    a            yes
    bd           yes
    cd           yes
    d            no
    y            yes
    xy           yes
    {a,b}        yes
    a            no
    a,b          yes
    c            yes
    a            no
    |}]

let%expect_test "where dune-glob differs from the EditorConfig spec" =
  matching "*" [ ".bashrc"; "a" ];
  matching "[a-c]" [ "b"; "-" ];
  matching "a/x[!a]y" [ "a/x/y" ];
  matching "{1..3}" [ "2"; "1..3" ];
  matching "{a}" [ "{a}"; "a" ];
  matching "a\\" [ "a\\"; "a" ];
  [%expect
    {|
    .bashrc      no
    a            yes
    b            no
    -            yes
    a/x/y        yes
    2            no
    1..3         yes
    {a}          no
    a            yes
    a\           no
    a            yes
    |}]

let%expect_test "a glob that dune-glob rejects is for no file" =
  matching "[ab" [ "[ab"; "a" ];
  matching "{a,b" [ "{a,b"; "a" ];
  matching "a]" [ "a]" ];
  matching "a}" [ "a}" ];
  [%expect
    {|
    [ab          no
    a            no
    {a,b         no
    a            no
    a]           no
    a}           no
    |}]

let%expect_test "a backslash makes a character stand for itself" =
  matching "\\*.clm" [ "*.clm"; "a.clm" ];
  matching "a\\?" [ "a?"; "ab" ];
  [%expect
    {|
    *.clm        yes
    a.clm        no
    a?           yes
    ab           no
    |}]

let%expect_test "many stars cost no more than one" =
  let glob = String.concat "" (List.init 30 (fun _ -> "*a")) in
  Format.printf "%b@." (matches glob (String.make 200 'a' ^ "b"));
  [%expect {| false |}]

let write directory name text =
  Fs.make_directory directory;
  Fs.write Path.(directory / name) text

let%expect_test "for_file reads the files above, up to a root" =
  Fs.with_temporary_directory ~prefix:"editorconfig" @@ fun top ->
  let project = Path.(top / "project") in
  let lib = Path.(project / "lib") in
  write top ".editorconfig"
    {|root = true
[*]
max_line_length = 72
tab_width = 3
|};
  write project ".editorconfig"
    {|root = true
[*]
indent_style = space
indent_size = 4
[*.clm]
max_line_length = 100
|};
  write lib ".editorconfig" {|[*.clm]
indent_size = 2
|};
  show (Editorconfig.for_file Path.(lib / "unsaved.clm"));
  show (Editorconfig.for_file Path.(project / "a.c"));
  write top "other" "";
  show (Editorconfig.for_file Path.(top / "other"));
  [%expect
    {|
    indent_style space, indent_size 2, tab_width 2, max_line_length 100
    indent_style space, indent_size 4, tab_width 4, max_line_length -
    indent_style -, indent_size -, tab_width 3, max_line_length 72
    |}]
