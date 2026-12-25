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
  [ ("shape.c6i", shape); ("shape.c6", shape_code); ("main.c6", main) ]

let%expect_test "no diagnostics, with files that are only open" =
  diagnostics files;
  [%expect
    {|
    shape.c6i:
    shape.c6:
    shape.c6i:
    main.c6:
    shape.c6:
    shape.c6i:
    |}]

let%expect_test "an error, its label and its note" =
  diagnostics
    [ ("main.c6", "int f();\nint main() {\n    return missing;\n}\n") ];
  [%expect
    {|
    main.c6:
      1:5-1:6 `f` is declared but not defined | missing a definition | help: declare a function that is defined in C with `extern`
      3:12-3:19 cannot find `missing` in this scope | not found in this scope
    |}]

let%expect_test "a change to an interface checks what includes it again" =
  diagnostics files
    ~changes:[ ("shape.c6i", "type Point = struct { int x; };") ];
  [%expect
    {|
    shape.c6i:
    shape.c6:
    shape.c6i:
    main.c6:
    shape.c6:
    shape.c6i:
    main.c6:
      15:19-15:22 cannot find `sum` in module `shape` | not found in `shape`
    shape.c6:
      1:36-1:37 no member `y` on type `Point` | unknown member
    shape.c6i:
    |}]

let%expect_test "a module that is not there" =
  diagnostics [ ("main.c6", "module m = #include \"m\";\n") ];
  [%expect
    {|
    main.c6:
      1:12-1:24 cannot find `m.c6i` or `m.c6` | module not found
    |}]

let%expect_test "characters are UTF-16 code units" =
  diagnostics [ ("main.c6", "/* é😀 */ int x = y;\n") ];
  [%expect
    {|
    main.c6:
      1:19-1:20 cannot find `y` in this scope | not found in this scope
    |}]

let places =
  [
    place "main.c6" "shape";
    place "main.c6" "shape\"";
    place "main.c6" "Id";
    place "main.c6" "Id" ~nth:1;
    place "main.c6" "RED" ~nth:1;
    place "main.c6" "colour";
    place "main.c6" "n * 2";
    place "main.c6" "shape::Point";
    place "main.c6" "Point";
    place "main.c6" "p, Id";
    place "main.c6" "i++";
    place "main.c6" "twice(i)";
    place "main.c6" "(i)";
    place "main.c6" "shape::sum";
    place "main.c6" "sum";
    place "main.c6" "copy.x";
    place "main.c6" "x + id";
    place "main.c6" "return";
    place "shape.c6" "Point";
    place "shape.c6" "sum";
    place "shape.c6i" "Point" ~nth:1;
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
    shape -> shape.c6i:1:1-1:1
    shape" -> shape.c6i:1:1-1:1
    Id -> main.c6:3:6-3:8
    Id -> main.c6:3:6-3:8
    RED -> main.c6:4:8-4:11
    colour -> main.c6:4:21-4:27
    n * 2 -> main.c6:8:15-8:16
    shape::Point -> shape.c6i:1:1-1:1
    Point -> shape.c6i:1:6-1:11
    p, Id -> main.c6:12:24-12:25
    i++ -> main.c6:13:14-13:15
    twice(i) -> main.c6:8:5-8:10
    (i) -> main.c6:8:5-8:10
    shape::sum -> shape.c6i:1:1-1:1
    sum -> shape.c6i:2:5-2:8
    copy.x -> main.c6:14:10-14:14
    x + id -> nothing
    return -> nothing
    Point -> shape.c6i:1:6-1:11
    sum -> shape.c6:1:5-1:8
    Point -> shape.c6i:1:6-1:11
    |}]

let%expect_test "in a file with errors" =
  let files =
    [ ("main.c6", "int f(int n) {\n    int m = n;\n    return m +;\n") ]
  in
  let places = [ place "main.c6" "m +"; place "main.c6" "n;" ] in
  hover files places;
  definition files places;
  [%expect
    {|
    m + -> int m
    n; -> int n
    m + -> main.c6:2:9-2:10
    n; -> main.c6:1:11-1:12
    |}]

let%expect_test "what a C header declares has a type and no place" =
  let files =
    [
      ( "main.c6",
        "module c = #include \"<stdlib.h>\";\n\
         int main() { return c::abs(c::EXIT_FAILURE); }\n" );
    ]
  in
  let places = [ place "main.c6" "abs"; place "main.c6" "EXIT_FAILURE" ] in
  hover files places;
  definition files places;
  [%expect
    {|
    abs -> int abs(int)
    EXIT_FAILURE -> int EXIT_FAILURE = 1
    abs -> nothing
    EXIT_FAILURE -> nothing
    |}]
