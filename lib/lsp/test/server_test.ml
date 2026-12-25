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

int main() { return #cast(int, RED); }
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
  [%expect
    {|
    shape.clmi:
    shape.clm:
    shape.clmi:
    main.clm:
    shape.clm:
    shape.clmi:
    |}]

let%expect_test "an error, its label and its note" =
  diagnostics
    [ ("main.clm", "int f();\nint main() {\n    return missing;\n}\n") ];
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
    shape.clmi:
    shape.clm:
    shape.clmi:
    main.clm:
    shape.clm:
    shape.clmi:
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

let places =
  [
    place "main.clm" "shape";
    place "main.clm" "shape\"";
    place "main.clm" "Id";
    place "main.clm" "Id" ~nth:1;
    place "main.clm" "RED" ~nth:1;
    place "main.clm" "colour";
    place "main.clm" "n * 2";
    place "main.clm" "shape::Point";
    place "main.clm" "Point";
    place "main.clm" "p, Id";
    place "main.clm" "i++";
    place "main.clm" "twice(i)";
    place "main.clm" "(i)";
    place "main.clm" "shape::sum";
    place "main.clm" "sum";
    place "main.clm" "copy.x";
    place "main.clm" "x + id";
    place "main.clm" "return";
    place "shape.clm" "Point";
    place "shape.clm" "sum";
    place "shape.clmi" "Point" ~nth:1;
  ]

let%expect_test "hover" =
  hover files places;
  [%expect
    {|
    shape -> module shape
    shape" -> module shape
    Id -> type Id = int;
    Id -> type Id = int;
    RED -> enum { ... } RED = 0
    colour -> enum { ... } colour
    n * 2 -> int n
    shape::Point -> module shape
    Point -> type Point = struct {
        int x;
        int y;
    };
    p, Id -> Point* p
    i++ -> int i
    twice(i) -> int twice(int)
    (i) -> int twice(int)
    shape::sum -> module shape
    sum -> int sum(Point*)
    copy.x -> Point copy
    x + id -> nothing
    return -> nothing
    Point -> type Point = struct {
        int x;
        int y;
    };
    sum -> int sum(Point*)
    Point -> type Point = struct {
        int x;
        int y;
    };
    |}]

let%expect_test "definition" =
  definition files places;
  [%expect
    {|
    shape -> shape.clmi:1:1-1:1
    shape" -> shape.clmi:1:1-1:1
    Id -> main.clm:3:6-3:8
    Id -> main.clm:3:6-3:8
    RED -> main.clm:4:8-4:11
    colour -> main.clm:4:21-4:27
    n * 2 -> main.clm:8:15-8:16
    shape::Point -> shape.clmi:1:1-1:1
    Point -> shape.clmi:1:6-1:11
    p, Id -> main.clm:12:24-12:25
    i++ -> main.clm:13:14-13:15
    twice(i) -> main.clm:8:5-8:10
    (i) -> main.clm:8:5-8:10
    shape::sum -> shape.clmi:1:1-1:1
    sum -> shape.clmi:2:5-2:8
    copy.x -> main.clm:14:10-14:14
    x + id -> nothing
    return -> nothing
    Point -> shape.clmi:1:6-1:11
    sum -> shape.clm:1:5-1:8
    Point -> shape.clmi:1:6-1:11
    |}]

let%expect_test "in a file with errors" =
  let files =
    [ ("main.clm", "int f(int n) {\n    int m = n;\n    return m +;\n") ]
  in
  let places = [ place "main.clm" "m +"; place "main.clm" "n;" ] in
  hover files places;
  definition files places;
  [%expect
    {|
    m + -> int m
    n; -> int n
    m + -> main.clm:2:9-2:10
    n; -> main.clm:1:11-1:12
    |}]

let%expect_test "what a C header declares has a type and no place" =
  let files =
    [
      ( "main.clm",
        "module c = #include \"<stdlib.h>\";\n\
         int main() { return c::abs(c::EXIT_FAILURE); }\n" );
    ]
  in
  let places = [ place "main.clm" "abs"; place "main.clm" "EXIT_FAILURE" ] in
  hover files places;
  definition files places;
  [%expect
    {|
    abs -> int abs(int)
    EXIT_FAILURE -> int EXIT_FAILURE = 1
    abs -> nothing
    EXIT_FAILURE -> nothing
    |}]
