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
  check []
    {|int f();
//  ^ error: `f` is declared but not defined | missing a definition | help: declare a function that is defined in C with `extern`
int main() { return missing; }
//                  ^^^^^^^ error: cannot find `missing` in this scope | not found in this scope
|}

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

let%expect_test "a struct that a call in a type uses gets a cycle, and loses it"
    =
  let main length =
    Format.asprintf
      {|int[size()] cells = { 1, 2 };
type Row = struct { int[%s] cells; };
constexpr int size() {
    Row row = {};
    return (int)row.cells[..].len;
}
|}
      length
  in
  let files = [ ("main.clm", main "2") ] in
  diagnostics files;
  print_endline "-- with a cycle";
  diagnostics files ~changes:[ ("main.clm", main "size()") ];
  print_endline "-- with another length, after the cycle";
  diagnostics files
    ~changes:[ ("main.clm", main "size()"); ("main.clm", main "1") ];
  [%expect
    {|
    main.clm:
    -- with a cycle
    main.clm:
      2:25-2:31 cycle detected when checking `size` | the body of `size` needs this value
    -- with another length, after the cycle
    main.clm:
      1:26-1:27 too many values for `int[1]` | no element left for this value
    |}]

let%expect_test "a length follows a constexpr function of another file" =
  let table body =
    Format.asprintf "constexpr int cells(int n) { return %s; }\n" body
  in
  let files =
    [
      ("table.clm", table "n");
      ( "main.clm",
        {|module table = #include "table";
int[table::cells(2)] numbers = { 1, 2 };
|}
      );
    ]
  in
  let change bodies =
    Format.printf "-- %s@." (String.concat ", then " bodies);
    diagnostics files
      ~changes:(List.map (fun body -> ("table.clm", table body)) bodies)
  in
  change [ "n - 1" ];
  change [ "n / 0" ];
  change [ "2 / (n - 2)" ];
  change [ "missing" ];
  change [ "1 +" ];
  change [ "missing"; "n" ];
  [%expect
    {|
    -- n - 1
    main.clm:
      2:37-2:38 too many values for `int[1]` | no element left for this value
    table.clm:
    -- n / 0
    main.clm:
    table.clm:
      1:39-1:40 this operation will fail at run time | this divides by zero
    -- 2 / (n - 2)
    main.clm:
      2:5-2:20 evaluation of the length of an array failed | the call of `cells` stops | note: in `cells`, at table.clm:1:37: this divides by zero
    table.clm:
    -- missing
    main.clm:
    table.clm:
      1:37-1:44 cannot find `missing` in this scope | not found in this scope
    -- 1 +
    main.clm:
    table.clm:
      1:40-1:41 expected an expression, found `;` | expected an expression
    -- missing, then n
    main.clm:
    table.clm:
    |}]

let%expect_test "a module that is not there" =
  check []
    {|module m = #include "m";
//         ^^^^^^^^^^^^ error: cannot find `m.clmi` or `m.clm` | module not found
|}

let%expect_test "characters are UTF-16 code units" =
  (* `é` is two bytes and one code unit of UTF-16, and `𝑥` four bytes and
     two, so `y` is three characters before where it is in bytes *)
  check []
    {|/* é𝑥 */ int x = y;
//               ^ error: cannot find `y` in this scope | not found in this scope
|}

(* The requests about names, from the editor to [Semantic] and back. What each
   query finds is tested in lib/semantic/test. Here the text before the names
   counts differently in bytes and in UTF-16, as above: in the place that is
   asked about, and in the places that are found, in this file and in others,
   also in one that is only on disk. *)
let unicode_files =
  {|//- /shape.clmi
/* é𝑥 */ type Point = struct { int x; int y; };
| // decl:shape
//            ^^^^^ Point decl def
/* é𝑥 */ int sum(Point* p);
//           ^^^ sum decl
//               ^^^^^ Point
//- /shape.clm
/* é𝑥 */ int sum(Point* p) { return p.x + p.y; }
| // def:shape
//           ^^^ sum def
//               ^^^^^ Point
//- /main.clm
module shape = #include "shape";
//     ^^^^^ shape

/* é𝑥 */ int area(shape::Point* p) { return shape::sum(p) + p.x; }
//                ^^^^^ shape
//                       ^^^^^ Point
//                              ^ p decl def
//                                   | return
//                                          ^^^^^ shape
//                                                 ^^^ sum
//                                                     ^ p
//                                                          ^ p
//- /other.clm closed
module shape = #include "shape";
//     ^^^^^ shape

/* é𝑥 */ int twice(shape::Point* p) { return 2 * shape::sum(p); }
//                 ^^^^^ shape
//                        ^^^^^ Point
//                                               ^^^^^ shape
//                                                      ^^^ sum
|}

let%expect_test
    "hover, declaration, definition, implementation, highlight and references" =
  check
    [ Hover; Declaration; Definition; Implementation; Highlight; References ]
    unicode_files;
  [%expect
    {|
    Point: type Point = struct {
        int x;
        int y;
    };
    sum: int sum(Point*)
    shape: module shape
    p: Point* p
    return: nothing
    |}]

let%expect_test "a client that offers UTF-8 gets characters in bytes" =
  check ~encoding:Utf_8 [ Declaration; Definition ] unicode_files

let%expect_test "a module in a parent directory" =
  check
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
  check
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
  check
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
  (* the interface is only on disk, where the link leads *)
  check [ Declaration ]
    {|//- /link -> /real
//- /real/shape.clmi closed
int one();
//  ^^^ decl:one
//- /link/main.clm
module shape = #include "shape";
int f() { return shape::one(); }
//                      ^^^ one
|};
  (* the interface is open, through the link, which leads to a directory with
     an empty file *)
  check [ Declaration ]
    {|//- /link -> /real
//- /real/other.clm closed
//- /link/shape.clmi
int one();
//  ^^^ one decl
//- /link/main.clm
module shape = #include "shape";
int f() { return shape::one(); }
//                      ^^^ one
|}

let%expect_test "a closed file has the URI of the folder that it is under" =
  (* `/real/other.clm` makes the directory that the links lead to *)
  check ~folders:[ "link" ]
    [ Declaration; Definition; References ]
    {|//- /link -> /real
//- /real/other.clm closed
//- /link/shape.clmi closed
int one();
//  ^^^ one decl
//- /link/shape.clm closed
int one() { return 1; }
//  ^^^ one def
//- /link/main.clm
module shape = #include "shape";
int f() { return shape::one(); }
//                      ^^^ one
|};
  (* of two folders that lead to one directory, the first *)
  check ~folders:[ "second"; "first" ] [ Declaration ]
    {|//- /first -> /real
//- /second -> /real
//- /real/other.clm closed
//- /second/shape.clmi closed
int one();
//  ^^^ decl:one
//- /first/main.clm
module shape = #include "shape";
int f() { return shape::one(); }
//                      ^^^ one
|};
  (* of two folders where one is in the other, the inner one, also if it comes
     last. `/real/li` is no folder of `/real/lib/shape.clmi`. *)
  check
    ~folders:[ "link"; "real/li"; "inner" ]
    [ Declaration ]
    {|//- /link -> /real
//- /inner -> /real/lib
//- /real/li/other.clm closed
//- /real/lib/other.clm closed
//- /inner/shape.clmi closed
int one();
//  ^^^ decl:one
//- /link/main.clm
module shape = #include "lib/shape";
int f() { return shape::one(); }
//                      ^^^ one
|};
  (* a link in a folder that leads to another place in it *)
  check ~folders:[ "link" ] [ Declaration ]
    {|//- /link -> /real
//- /real/alias -> /real/lib
//- /real/lib/other.clm closed
//- /link/lib/shape.clmi closed
int one();
//  ^^^ decl:one
//- /link/main.clm
module shape = #include "alias/shape";
int f() { return shape::one(); }
//                      ^^^ one
|};
  (* a file under no folder has its path without links *)
  check ~folders:[ "link" ] [ Declaration ]
    {|//- /link -> /real
//- /real/vendor -> /elsewhere
//- /elsewhere/shape.clmi closed
int one();
//  ^^^ decl:one
//- /link/main.clm
module shape = #include "vendor/shape";
int f() { return shape::one(); }
//                      ^^^ one
|}

let%expect_test "an open file keeps its URI, and not that of its folder" =
  check ~folders:[ "link" ]
    [ Declaration; References ]
    {|//- /link -> /real
//- /real/other.clm closed
//- /real/shape.clmi
int one();
//  ^^^ one decl
//- /link/main.clm
module shape = #include "shape";
int f() { return shape::one(); }
//                      ^^^ one
|}

let%expect_test
    "a file open under two URIs has the URI of the text that is read" =
  (* `area` is on another line in each. Which of the two is read depends on the
     hash table of the server, but the range must be that of `area` in the text
     at the URI. *)
  let through_link =
    ("link/shape.clm", {|int area(int side) { return side * side; }
|})
  in
  let through_real =
    ("real/shape.clm", {|

int area(int side) { return side * side; }
|})
  in
  let main =
    ( "link/main.clm",
      {|module shape = #include "shape";
int twice(int side) { return 2 * shape::area(side); }
|}
    )
  in
  let range_of_area = function
    | "link/shape.clm" -> "1:5-1:9"
    | "real/shape.clm" -> "3:5-3:9"
    | name -> failwith name
  in
  let definition_with opened =
    session ~folders:[ "link" ] @@ fun session ->
    Fs.make_directory Path.(session.directory / "real");
    Fs.symlink ~target:(Path.of_string "real") Path.(session.directory / "link");
    List.iter (open_file session) (opened @ [ main ]);
    ignore (session.received session.open_files);
    match
      session.answer_of "textDocument/definition"
        [
          text_document session.directory "link/main.clm";
          ("position", `Assoc [ ("line", `Int 1); ("character", `Int 40) ]);
        ]
    with
    | Error error -> print_endline (error_message session.directory error)
    | Ok locations ->
        Get.to_list locations
        |> List.iter (fun location ->
            let name =
              path_of_uri session.directory (Get.member "uri" location)
              |> Path.to_string
            in
            let range = show_range (Get.member "range" location) in
            if String.equal range (range_of_area name) then
              print_endline "the URI and the range are of one text"
            else Format.printf "%s has no `area` at %s@." name range)
  in
  definition_with [ through_link; through_real ];
  definition_with [ through_real; through_link ];
  [%expect
    {|
    the URI and the range are of one text
    the URI and the range are of one text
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
