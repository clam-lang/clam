open Client

let main =
  {|module shape = #include "shape";

type Id = int;
enum { RED, GREEN } colour = GREEN;

int twice(int n);

int twice(int n) {
    return n * 2;
}

int area(shape::Point* p, Id id) {
    for (int i = 0; i < 2; i++) twice(i);
    auto copy = *p;
    return shape::sum(p) + copy.x + id;
}

int main() { return (int)RED; }
|}

let shape = {|type Point = struct { int x; int y; };
int sum(Point* p);
|}

let shape_code = {|int sum(Point* p) { return p.x + p.y; }
|}

let files =
  [ ("shape.clmi", shape); ("shape.clm", shape_code); ("main.clm", main) ]

let%expect_test "no diagnostics, with files that are only open" =
  diagnostics files;
  [%expect {|
    main.clm:
    shape.clm:
    shape.clmi:
    |}]

let%expect_test "an error, its label and its note" =
  diagnostics [ ("main.clm", {|int f();
int main() {
    return missing;
}
|}) ];
  [%expect
    {|
    main.clm:
      1:5-1:6 `f` is declared but not defined | missing a definition | help: declare a function that is defined in C with `extern`
      3:12-3:19 cannot find `missing` in this scope | not found in this scope
    |}]

let%expect_test "a change to an interface checks what includes it again" =
  diagnostics files
    ~changes:[ ("shape.clmi", "type Point = struct { int x; };") ];
  [%expect
    {|
    main.clm:
      15:19-15:22 cannot find `sum` in module `shape` | not found in `shape`
    shape.clm:
      1:36-1:37 no member `y` on type `Point` | unknown member
    shape.clmi:
    |}]

let%expect_test "a module that is not there" =
  diagnostics [ ("main.clm", "module m = #include \"m\";\n") ];
  [%expect
    {|
    main.clm:
      1:12-1:24 cannot find `m.clmi` or `m.clm` | module not found
    |}]

let%expect_test "characters are UTF-16 code units" =
  diagnostics [ ("main.clm", "/* é😀 */ int x = y;\n") ];
  [%expect
    {|
    main.clm:
      1:19-1:20 cannot find `y` in this scope | not found in this scope
    |}]

(* The requests about names, from the editor to [Semantic] and back. What each
   query finds is tested in lib/semantic/test. Here `é` is two bytes and one
   UTF-16 code unit, and `😀` four bytes and two, so a name after them is three
   characters before where it is in bytes: in the place that is asked about,
   and in the places that are found, in this file and in others. *)
let unicode_files =
  [
    ( "shape.clmi",
      {|/* é😀 */ type Point = struct { int x; int y; };
/* é😀 */ int sum(Point* p);
|}
    );
    ("shape.clm", {|/* é😀 */ int sum(Point* p) { return p.x + p.y; }
|});
    ( "main.clm",
      {|module shape = #include "shape";

/* é😀 */ int area(shape::Point* p) { return shape::sum(p) + p.x; }
|}
    );
  ]

let%expect_test "hover" =
  hover unicode_files [ place "main.clm" "sum(p)"; place "main.clm" "return" ];
  [%expect {|
    sum(p) -> int sum(Point*)
    return -> nothing
    |}]

let%expect_test "declaration, definition and implementation" =
  let places =
    [
      place "main.clm" "shape::sum";
      place "main.clm" "sum(p)";
      place "main.clm" "Point";
    ]
  in
  declaration unicode_files places;
  definition unicode_files places;
  implementation unicode_files places;
  [%expect
    {|
    shape::sum -> shape.clmi:1:1-1:1
    sum(p) -> shape.clmi:2:15-2:18
    Point -> shape.clmi:1:16-1:21
    shape::sum -> shape.clm:1:1-1:1
    sum(p) -> shape.clm:1:15-1:18
    Point -> shape.clmi:1:16-1:21
    shape::sum -> shape.clm:1:1-1:1
    sum(p) -> shape.clm:1:15-1:18
    Point -> shape.clmi:1:16-1:21
    |}]

let%expect_test "highlight" =
  highlight unicode_files [ place "main.clm" "p)" ];
  [%expect {| p) -> 3:34-3:35, 3:57-3:58, 3:62-3:63 |}]

let%expect_test "a client that offers UTF-8 gets characters in bytes" =
  definition ~encoding:Utf_8 unicode_files
    [ place "main.clm" "sum(p)"; place "main.clm" "Point" ];
  [%expect
    {|
    sum(p) -> shape.clm:1:18-1:21
    Point -> shape.clmi:1:19-1:24
    |}]

let%expect_test "references, with the declaration and without" =
  let saved =
    [
      ( "other.clm",
        {|module shape = #include "shape";

/* é😀 */ int twice(shape::Point* p) { return 2 * shape::sum(p); }
|}
      );
    ]
  in
  let places = [ place "main.clm" "sum(p)" ] in
  references ~saved unicode_files places;
  references ~saved ~include_declaration:false unicode_files places;
  [%expect
    {|
    sum(p) -> main.clm:3:53-3:56, other.clm:3:58-3:61, shape.clm:1:15-1:18, shape.clmi:2:15-2:18
    sum(p) -> main.clm:3:53-3:56, other.clm:3:58-3:61
    |}]

let%expect_test "a module in a parent directory" =
  check_targets
    [ Declaration; Definition ]
    {|//- /app/main.clm saved
module shape = #include "../lib/shape";
int f() { return shape::one(); }
//                      ^^^ one
//- /lib/shape.clmi closed
int one();
//  ^^^ decl:one
//- /lib/shape.clm closed
int one() { return 1; }
//  ^^^ def:one
|};
  check_targets
    [ Declaration; Definition ]
    {|//- /app/main.clm saved
module shape = #include "../lib/shape";
int f() { return shape::one(); }
//                      ^^^ one
//- /lib/shape.clmi
int one();
//  ^^^ one decl
//- /lib/shape.clm closed
int one() { return 1; }
//  ^^^ def:one
|};
  check_targets
    [ Declaration; Definition ]
    {|//- /app/main.clm saved
module shape = #include "../lib/shape";
int f() { return shape::one(); }
//                      ^^^ one
//- /lib/shape.clmi closed
int one();
//  ^^^ decl:one
//- /lib/shape.clm
int one() { return 1; }
//  ^^^ one def
|}

let%expect_test "files opened through a symbolic link" =
  let main =
    ( "link/main.clm",
      {|module shape = #include "shape";
int f() { return shape::one(); }
|} )
  in
  let interface = "int one();\n" in
  let places = [ place "link/main.clm" "one" ] in
  let links = [ ("link", "real") ] in
  declaration ~links ~saved:[ ("real/shape.clmi", interface) ] [ main ] places;
  declaration ~links
    ~saved:[ ("real/other.clm", "") ]
    [ main; ("link/shape.clmi", interface) ]
    places;
  [%expect
    {|
    one -> real/shape.clmi:1:5-1:8
    one -> link/shape.clmi:1:5-1:8
    |}]

let%expect_test "a client that can watch files is asked to" =
  let show capabilities =
    session ~capabilities @@ fun { received; _ } ->
    received String.Set.empty |> List.iter show_watched
  in
  show watching_files;
  [%expect
    {| workspace/didChangeWatchedFiles {"watchers":[{"globPattern":"**/*.{clm,clmi,h}"}]} |}];
  show (`Assoc []);
  [%expect {| |}]

let%expect_test "a change checks again only the open files that read it" =
  session @@ fun session ->
  open_file session ("shape.clmi", "type Point = struct { int x; int y; };\n");
  open_file session
    ( "main.clm",
      "module shape = #include \"shape\";\n\
       int f(shape::Point p) { return p.x; }\n" );
  open_file session ("notes.clm", "int count = 0;\n");
  show_received session;
  [%expect {|
    main.clm:
    notes.clm:
    shape.clmi:
    |}];
  change_file session ("notes.clm", "int count = zero;\n");
  show_received session;
  [%expect
    {|
    notes.clm:
      1:13-1:17 cannot find `zero` in this scope | not found in this scope
    |}];
  change_file session ("shape.clmi", "type Point = struct { int y; };\n");
  show_received session;
  [%expect
    {|
    main.clm:
      2:34-2:35 no member `x` on type `Point` | unknown member
    shape.clmi:
    |}]

let%expect_test "a change on disk checks again only the open files that read it"
    =
  session @@ fun session ->
  save session.directory
    ("shape.clmi", "type Point = struct { int x; int y; };\n");
  save session.directory ("other.clmi", "int one();\n");
  open_file session
    ( "main.clm",
      "module shape = #include \"shape\";\n\
       int f(shape::Point p) { return p.x; }\n" );
  open_file session ("notes.clm", "int count = 0;\n");
  show_received session;
  [%expect {|
    main.clm:
    notes.clm:
    |}];
  save_file session ("shape.clmi", "type Point = struct { int y; };\n");
  changed_on_disk session [ "shape.clmi" ];
  show_received session;
  [%expect
    {|
    main.clm:
      2:34-2:35 no member `x` on type `Point` | unknown member
    |}];
  save_file session ("other.clmi", "int two();\n");
  changed_on_disk session [ "other.clmi" ];
  show_received session;
  [%expect {| |}]

let%expect_test "files that change on disk" =
  session @@ fun session ->
  open_file session
    ( "main.clm",
      "module m = #include \"m\";\n\
       module c = #include \"c.h\";\n\
       int f() { return m::one() + c::two(); }\n" );
  show_received session;
  [%expect
    {|
    main.clm:
      1:12-1:24 cannot find `m.clmi` or `m.clm` | module not found
      2:12-2:26 failed to read C headers | cannot be read as C | note: 'c.h' file not found
    |}];
  save_file session ("m.clmi", "int one();\n");
  save_file session ("c.h", "int two(void);\n");
  changed_on_disk session [ "m.clmi"; "c.h" ];
  show_received session;
  [%expect {| main.clm: |}];
  save_file session ("c.h", "int three(void);\n");
  changed_on_disk session [ "c.h" ];
  show_received session;
  [%expect
    {|
    main.clm:
      3:32-3:35 cannot find `two` in module `c` | not found in `c`
    |}];
  remove_file session "m.clmi";
  changed_on_disk session [ "m.clmi" ];
  show_received session;
  [%expect
    {|
    main.clm:
      1:12-1:24 cannot find `m.clmi` or `m.clm` | module not found
      3:32-3:35 cannot find `two` in module `c` | not found in `c`
    |}]

let%expect_test "a header that changes, in a project reached by a symbolic link"
    =
  session @@ fun session ->
  Fs.make_directory Path.(session.directory / "real");
  Fs.symlink ~target:(Path.of_string "real") Path.(session.directory / "link");
  save_file session ("real/c.h", "int two(void);\n");
  open_file session
    ( "link/main.clm",
      "module c = #include \"c.h\";\nint f() { return c::two(); }\n" );
  show_received session;
  [%expect {| main.clm: |}];
  save_file session ("real/c.h", "int six(void);\n");
  changed_on_disk session [ "link/c.h" ];
  show_received session;
  [%expect
    {|
    main.clm:
      2:21-2:24 cannot find `two` in module `c` | not found in `c`
    |}]

let%expect_test "a header that is open and saved" =
  session @@ fun session ->
  save_file session ("c.h", "int two(void);\n");
  open_file session
    ("main.clm", "module c = #include \"c.h\";\nint f() { return c::two(); }\n");
  show_received session;
  [%expect {| main.clm: |}];
  open_file session ("c.h", "int two(void);\n");
  change_file session ("c.h", "int six(void);\n");
  show_received session;
  [%expect
    {|
    c.h:
      1:1-1:1 `c.h` is not a `.clm` file
    main.clm:
    |}];
  save_file session ("c.h", "int six(void);\n");
  changed_on_disk session [ "c.h" ];
  show_received session;
  [%expect
    {|
    c.h:
      1:1-1:1 `c.h` is not a `.clm` file
    main.clm:
      2:21-2:24 cannot find `two` in module `c` | not found in `c`
    |}]

let%expect_test "a header is read again when it or one that it includes changes"
    =
  session @@ fun session ->
  save_file session ("c.h", "#include \"d.h\"\nint two(void);\n");
  save_file session ("d.h", "int four(void);\n");
  open_file session
    ( "main.clm",
      "module c = #include \"c.h\";\nint f() { return c::two() + c::four(); }\n"
    );
  show_received session;
  [%expect {| main.clm: |}];
  save_file session ("c.h", "#include \"d.h\"\nint six(void);\n");
  changed_on_disk session [ "c.h" ];
  show_received session;
  [%expect
    {|
    main.clm:
      2:21-2:24 cannot find `two` in module `c` | not found in `c`
    |}];
  save_file session ("d.h", "int nine(void);\n");
  changed_on_disk session [ "d.h" ];
  show_received session;
  [%expect
    {|
    main.clm:
      2:21-2:24 cannot find `two` in module `c` | not found in `c`
      2:32-2:36 cannot find `four` in module `c` | not found in `c`
    |}]

let%expect_test "an open file that changes on disk" =
  session @@ fun session ->
  open_file session ("m.clmi", "int one();\n");
  open_file session
    ("main.clm", "module m = #include \"m\";\nint f() { return m::one(); }\n");
  show_received session;
  [%expect {|
    m.clmi:
    main.clm:
    |}];
  save_file session ("m.clmi", "int two();\n");
  changed_on_disk session [ "m.clmi" ];
  show_received session;
  [%expect {| |}]

let%expect_test "the server formats documents" =
  capability "documentFormattingProvider";
  [%expect {| true |}]

let%expect_test "formatting replaces the lines that change, saved or not" =
  formatting [ ("main.clm", {|int main(){
int x=1;
return x;}|}) ] "main.clm";
  [%expect
    {|
    1:1-3:11:
    int main() {
        int x = 1;
        return x;
    }
    |}]

let%expect_test "two lines apart that change are two edits" =
  formatting [ ("main.clm", {|int  x;
int y;
int  z;
|}) ] "main.clm";
  [%expect {|
    1:1-2:1:
    int x;
    3:1-4:1:
    int z;
    |}]

let%expect_test
    "indenting the whole file again keeps the lines with no indentation" =
  formatting
    ~saved:[ (".editorconfig", {|[*.clm]
indent_size = 2
|}) ]
    [
      ( "main.clm",
        {|int main() {
    int x = 1;
    if (x) {
        x = 2;
    }
    return x;
}

int two() {
    int y = 2;
    return y;
}
|}
      );
    ]
    "main.clm";
  [%expect
    {|
    2:1-7:1:
      int x = 1;
      if (x) {
        x = 2;
      }
      return x;
    10:1-12:1:
      int y = 2;
      return y;
    |}]

let%expect_test "the end of the text is counted in UTF-16 code units" =
  formatting [ ("main.clm", {|int  x;
/* é😀 */ int  y;|}) ] "main.clm";
  [%expect {|
    1:1-2:18:
    int x;
    /* é😀 */ int y;
    |}]

let%expect_test "a formatted text gets no edits" =
  formatting [ ("main.clm", "int main() { return 0; }\n") ] "main.clm";
  [%expect {| no edits |}]

let%expect_test "a file that is turned off gets no edits" =
  formatting [ ("main.clm", {|// clam-fmt: off
int  x;
|}) ] "main.clm";
  [%expect {| no edits |}]

let%expect_test "a file that is not open gets nothing" =
  formatting [] "main.clm";
  [%expect {| nothing |}]

let loop =
  {|void f(int n) { for (int i = 0; i < n; i++) { print(c"%d of %d\n", i, n); } }|}

let%expect_test "the editor can indent with tabs" =
  formatting ~insert_spaces:false ~tab_size:8 [ ("main.clm", loop) ] "main.clm";
  [%expect
    {|
    1:1-1:78:
    void f(int n) {
    <TAB>for (int i = 0; i < n; i++) {
    <TAB><TAB>print(c"%d of %d\n", i, n);
    <TAB>}
    }
    |}]

let%expect_test "the .editorconfig wins over the editor" =
  formatting ~tab_size:8
    ~saved:
      [ (".editorconfig", {|[*.clm]
indent_size = 2
max_line_length = 40
|}) ]
    [ ("main.clm", loop) ]
    "main.clm";
  [%expect
    {|
    1:1-1:78:
    void f(int n) {
      for (int i = 0; i < n; i++) {
        print(c"%d of %d\n", i, n);
      }
    }
    |}]

let%expect_test "the editor fills in what the .editorconfig leaves out" =
  formatting ~insert_spaces:false ~tab_size:8
    ~saved:[ (".editorconfig", {|[*.clm]
max_line_length = 40
|}) ]
    [ ("main.clm", loop) ]
    "main.clm";
  [%expect
    {|
    1:1-1:78:
    void f(int n) {
    <TAB>for (int i = 0; i < n; i++) {
    <TAB><TAB>print(
    <TAB><TAB><TAB>c"%d of %d\n",
    <TAB><TAB><TAB>i,
    <TAB><TAB><TAB>n
    <TAB><TAB>);
    <TAB>}
    }
    |}]

let%expect_test "a syntax error gets no edits, as the diagnostics show it" =
  formatting [ ("main.clm", "int  x = ;\n") ] "main.clm";
  [%expect {| no edits |}]

let%expect_test "a wrong comment for clam-fmt is an error" =
  formatting [ ("main.clm", {|int  x;
// clam-fmt: of
|}) ] "main.clm";
  [%expect {| error -32803: line 2: unknown `clam-fmt` comment |}]

let%expect_test "an .editorconfig that cannot be read is an error" =
  formatting
    ~saved:[ (".editorconfig", {|[*]
indent_size = 2
|}) ]
    ~unreadable:[ ".editorconfig" ]
    [ ("main.clm", "int  x;\n") ]
    "main.clm";
  [%expect
    {| error -32803: cannot read the .editorconfig of main.clm: .editorconfig: Permission denied |}]
