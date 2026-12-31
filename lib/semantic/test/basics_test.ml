open Places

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
    x + id -> int x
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

let%expect_test "declaration" =
  declaration files places;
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
    twice(i) -> main.clm:6:5-6:10
    (i) -> main.clm:6:5-6:10
    shape::sum -> shape.clmi:1:1-1:1
    sum -> shape.clmi:2:5-2:8
    copy.x -> main.clm:14:10-14:14
    x + id -> shape.clmi:1:27-1:28
    return -> nothing
    Point -> shape.clmi:1:6-1:11
    sum -> shape.clmi:2:5-2:8
    Point -> shape.clmi:1:6-1:11
    |}]

let%expect_test "definition" =
  definition files places;
  [%expect
    {|
    shape -> shape.clm:1:1-1:1
    shape" -> shape.clm:1:1-1:1
    Id -> main.clm:3:6-3:8
    Id -> main.clm:3:6-3:8
    RED -> main.clm:4:8-4:11
    colour -> main.clm:4:21-4:27
    n * 2 -> main.clm:8:15-8:16
    shape::Point -> shape.clm:1:1-1:1
    Point -> shape.clmi:1:6-1:11
    p, Id -> main.clm:12:24-12:25
    i++ -> main.clm:13:14-13:15
    twice(i) -> main.clm:8:5-8:10
    (i) -> main.clm:8:5-8:10
    shape::sum -> shape.clm:1:1-1:1
    sum -> shape.clm:1:5-1:8
    copy.x -> main.clm:14:10-14:14
    x + id -> shape.clmi:1:27-1:28
    return -> nothing
    Point -> shape.clmi:1:6-1:11
    sum -> shape.clm:1:5-1:8
    Point -> shape.clmi:1:6-1:11
    |}]

let%expect_test "highlight" =
  highlight files places;
  [%expect
    {|
    shape -> 1:8-1:13, 12:10-12:15, 15:12-15:17
    shape" -> nothing
    Id -> 3:6-3:8, 12:27-12:29
    Id -> 3:6-3:8, 12:27-12:29
    RED -> 4:8-4:11, 18:26-18:29
    colour -> 4:21-4:27
    n * 2 -> 8:15-8:16, 9:12-9:13
    shape::Point -> 1:8-1:13, 12:10-12:15, 15:12-15:17
    Point -> 12:17-12:22
    p, Id -> 12:24-12:25, 14:18-14:19, 15:23-15:24
    i++ -> 13:14-13:15, 13:21-13:22, 13:28-13:29, 13:39-13:40
    twice(i) -> 6:5-6:10, 8:5-8:10, 13:33-13:38
    (i) -> 6:5-6:10, 8:5-8:10, 13:33-13:38
    shape::sum -> 1:8-1:13, 12:10-12:15, 15:12-15:17
    sum -> 15:19-15:22
    copy.x -> 14:10-14:14, 15:28-15:32
    x + id -> 15:33-15:34
    return -> nothing
    Point -> 1:9-1:14
    sum -> 1:5-1:8
    Point -> 1:6-1:11, 2:9-2:14
    |}]

let%expect_test "highlight what is spelled alike but is another" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
    int checks = 0;

    bool same(elem::Key a, elem::Key b) {
        checks++;
        return elem::compare(a, b) == 0;
    }
}

module a = cell(int_ord);
module b = cell(int_ord);
module again = a;

int first(int x) { return x; }

int second(int x) { return x + a::checks + b::checks + again::checks; }
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "Ord {";
      place "main.clm" "Ord)";
      place "main.clm" "int_ord {";
      place "main.clm" "cell(elem";
      place "main.clm" "cell(int_ord)";
      place "main.clm" "elem : Ord";
      place "main.clm" "elem::Key a";
      place "main.clm" "Key a, elem";
      place "main.clm" "checks++";
      place "main.clm" "a::checks";
      place "main.clm" "checks + b";
      place "main.clm" "a = cell";
      place "main.clm" "x; }";
      place "main.clm" "x + a";
    ]
  in
  highlight files places;
  [%expect
    {|
    Ord { -> 1:13-1:16, 12:20-12:23
    Ord) -> 1:13-1:16, 12:20-12:23
    int_ord { -> 6:8-6:15, 21:17-21:24, 22:17-22:24
    cell(elem -> nothing
    cell(int_ord) -> 21:12-21:16, 22:12-22:16
    elem : Ord -> nothing
    elem::Key a -> 15:15-15:19, 15:28-15:32, 17:16-17:20
    Key a, elem -> 15:21-15:24, 15:34-15:37
    checks++ -> 13:9-13:15, 16:9-16:15, 27:35-27:41, 27:47-27:53, 27:63-27:69
    a::checks -> 21:8-21:9, 23:16-23:17, 27:32-27:33
    checks + b -> 13:9-13:15, 16:9-16:15, 27:35-27:41, 27:47-27:53, 27:63-27:69
    a = cell -> 21:8-21:9, 23:16-23:17, 27:32-27:33
    x; } -> 25:15-25:16, 25:27-25:28
    x + a -> 27:16-27:17, 27:28-27:29
    |}]

let%expect_test "highlight what has one definition" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
    int cells(elem::Key a, elem::Key b) { return elem::compare(a, b); }
}

module tree(item : Ord) {
    int trees(item::Key a, item::Key b) { return item::compare(a, b); }
}

module s : Ord<Key = int> = int_ord;

int both(int a) { return s::compare(a, a) + int_ord::compare(a, a); }
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "compare(Key";
      place "main.clm" "compare(a, b)";
      place "main.clm" "compare(a, b)" ~nth:1;
      place "main.clm" "compare(int";
      place "main.clm" "compare(a, a) +";
      place "main.clm" "Key b) { return elem";
    ]
  in
  highlight files places;
  [%expect
    {|
    compare(Key -> 3:9-3:16
    compare(a, b) -> 13:56-13:63
    compare(a, b) -> 17:56-17:63
    compare(int -> 9:9-9:16, 22:29-22:36, 22:54-22:61
    compare(a, a) + -> 9:9-9:16, 22:29-22:36, 22:54-22:61
    Key b) { return elem -> 13:21-13:24, 13:34-13:37
    |}]

let%expect_test "references" =
  let other =
    {|module shape = #include "shape";

int perimeter(shape::Point* p) { return shape::sum(p) * 2; }

int sum(int a) { return a; }
|}
  in
  let saved =
    [
      ("shape.clmi", shape);
      ("shape.clm", shape_code);
      ("other.clm", other);
      ("_build/default/other.clm", other);
      ("notes/unrelated.clm", "int count() { return 0; }\n");
    ]
  in
  let files = [ ("main.clm", main) ] in
  let places =
    [
      place "main.clm" "sum";
      place "main.clm" "Point*";
      place "main.clm" "copy =";
    ]
  in
  references ~saved files places;
  references ~saved ~include_declaration:false files places;
  [%expect
    {|
    sum -> main.clm:15:19-15:22, other.clm:3:48-3:51, shape.clm:1:5-1:8, shape.clmi:2:5-2:8
    Point* -> main.clm:12:17-12:22, other.clm:3:22-3:27, shape.clm:1:9-1:14, shape.clmi:1:6-1:11, shape.clmi:2:9-2:14
    copy = -> main.clm:14:10-14:14, main.clm:15:28-15:32
    sum -> main.clm:15:19-15:22, other.clm:3:48-3:51
    Point* -> main.clm:12:17-12:22, other.clm:3:22-3:27, shape.clm:1:9-1:14, shape.clmi:2:9-2:14
    copy = -> main.clm:15:28-15:32
    |}]

let%expect_test "a path through a `using`" =
  let files =
    [
      ("inner.clmi", "int f();\n");
      ("lib.clmi", {|module inner = #include "inner";
|});
      ( "main.clm",
        {|module lib = #include "lib";
using lib::inner;

int g() { return inner::f() + lib::inner::f(); }
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "inner::f";
      place "main.clm" "f()";
      place "main.clm" "lib::inner::f";
      place "main.clm" "inner::f" ~nth:1;
      place "main.clm" "f()" ~nth:1;
    ]
  in
  hover files places;
  declaration files places;
  [%expect
    {|
    inner::f -> module inner
    f() -> int f()
    lib::inner::f -> module lib
    inner::f -> module inner
    f() -> int f()
    inner::f -> inner.clmi:1:1-1:1
    f() -> inner.clmi:1:5-1:6
    lib::inner::f -> lib.clmi:1:1-1:1
    inner::f -> inner.clmi:1:1-1:1
    f() -> inner.clmi:1:5-1:6
    |}]

let%expect_test "an alias of a module" =
  let files =
    [
      ("inner.clmi", "int f();\n");
      ("lib.clmi", {|module inner = #include "inner";
|});
      ( "main.clm",
        {|module lib = #include "lib";
module again = lib::inner;

int g() { return again::f(); }
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "again =";
      place "main.clm" "lib::inner";
      place "main.clm" "inner;";
      place "main.clm" "again::f";
      place "main.clm" "f()";
    ]
  in
  hover files places;
  declaration files places;
  [%expect
    {|
    again = -> module inner
    lib::inner -> module lib
    inner; -> module inner
    again::f -> module inner
    f() -> int f()
    again = -> inner.clmi:1:1-1:1
    lib::inner -> lib.clmi:1:1-1:1
    inner; -> inner.clmi:1:1-1:1
    again::f -> inner.clmi:1:1-1:1
    f() -> inner.clmi:1:5-1:6
    |}]

let%expect_test "members" =
  let files =
    [
      ( "main.clm",
        {|type Point = struct {
    int x;
    struct {
        int depth;
    };
};

type Size = struct { int x; int y; };

type Number = union {
    int whole;
    float part;
};

type Token = enum union {
    long number;
    void end;
};

module type Any { type Key; }

module boxes(elem : Any) {
    type Box = struct { elem::Key* key; int count; };

    int count_of(Box* box) { return box.count; }
}

module ints { type Key = int; }

module a = boxes(ints);
module b = boxes(ints);

int sum(Point p, Size s, Number n, a::Box* first, b::Box* second) {
    Point copy = { .x = 1, .depth = 2 };
    return p.x + copy.x + s.x + p.depth + n.whole + first.count + second.count;
}

long value(Token token) {
    Token other = { .number = 5 };
    switch (token) {
    case .number(n): return n;
    case .end: return value(other);
    }
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "x;";
      place "main.clm" "x = 1";
      place "main.clm" "x + copy";
      place "main.clm" "x; int y";
      place "main.clm" "x + p.depth";
      place "main.clm" "depth;";
      place "main.clm" "depth = 2";
      place "main.clm" "depth + n";
      place "main.clm" "whole;";
      place "main.clm" "whole + first";
      place "main.clm" "count; }";
      place "main.clm" "count; }" ~nth:1;
      place "main.clm" "count + second";
      place "main.clm" "count;\n}";
      place "main.clm" "number;";
      place "main.clm" "number = 5";
      place "main.clm" "number(n)";
    ]
  in
  hover files places;
  definition files places;
  highlight files places;
  [%expect
    {|
    x; -> int x
    x = 1 -> int x
    x + copy -> int x
    x; int y -> int x
    x + p.depth -> int x
    depth; -> int depth
    depth = 2 -> int depth
    depth + n -> int depth
    whole; -> int whole
    whole + first -> int whole
    count; } -> int count
    count; } -> int count
    count + second -> int count
    count;
    } -> int count
    number; -> long number
    number = 5 -> long number
    number(n) -> long number
    x; -> main.clm:2:9-2:10
    x = 1 -> main.clm:2:9-2:10
    x + copy -> main.clm:2:9-2:10
    x; int y -> main.clm:8:26-8:27
    x + p.depth -> main.clm:8:26-8:27
    depth; -> main.clm:4:13-4:18
    depth = 2 -> main.clm:4:13-4:18
    depth + n -> main.clm:4:13-4:18
    whole; -> main.clm:11:9-11:14
    whole + first -> main.clm:11:9-11:14
    count; } -> main.clm:23:45-23:50
    count; } -> main.clm:23:45-23:50
    count + second -> main.clm:23:45-23:50
    count;
    } -> main.clm:23:45-23:50
    number; -> main.clm:16:10-16:16
    number = 5 -> main.clm:16:10-16:16
    number(n) -> main.clm:16:10-16:16
    x; -> 2:9-2:10, 34:21-34:22, 35:14-35:15, 35:23-35:24
    x = 1 -> 2:9-2:10, 34:21-34:22, 35:14-35:15, 35:23-35:24
    x + copy -> 2:9-2:10, 34:21-34:22, 35:14-35:15, 35:23-35:24
    x; int y -> 8:26-8:27, 35:29-35:30
    x + p.depth -> 8:26-8:27, 35:29-35:30
    depth; -> 4:13-4:18, 34:29-34:34, 35:35-35:40
    depth = 2 -> 4:13-4:18, 34:29-34:34, 35:35-35:40
    depth + n -> 4:13-4:18, 34:29-34:34, 35:35-35:40
    whole; -> 11:9-11:14, 35:45-35:50
    whole + first -> 11:9-11:14, 35:45-35:50
    count; } -> 23:45-23:50, 25:41-25:46, 35:59-35:64, 35:74-35:79
    count; } -> 23:45-23:50, 25:41-25:46, 35:59-35:64, 35:74-35:79
    count + second -> 23:45-23:50, 25:41-25:46, 35:59-35:64, 35:74-35:79
    count;
    } -> 23:45-23:50, 25:41-25:46, 35:59-35:64, 35:74-35:79
    number; -> 16:10-16:16, 39:22-39:28, 41:11-41:17
    number = 5 -> 16:10-16:16, 39:22-39:28, 41:11-41:17
    number(n) -> 16:10-16:16, 39:22-39:28, 41:11-41:17
    |}]

let%expect_test "a member of a body in a module type" =
  let files =
    [
      ( "main.clm",
        {|module type Pairs {
    type Pair = struct { int first; };
}

module q {
    type Pair = struct { int first; };
}

module p : Pairs = q;
module r : Pairs = q;

int sum(p::Pair one, r::Pair two, q::Pair three) {
    return one.first + two.first + three.first;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "first + two";
      place "main.clm" "first + three";
      place "main.clm" "first;\n}";
    ]
  in
  hover files places;
  definition files places;
  highlight files places;
  [%expect
    {|
    first + two -> int first
    first + three -> int first
    first;
    } -> int first
    first + two -> nothing
    first + three -> nothing
    first;
    } -> main.clm:6:30-6:35
    first + two -> 13:16-13:21
    first + three -> 13:28-13:33
    first;
    } -> 6:30-6:35, 13:42-13:47
    |}]

let%expect_test "in a file with errors" =
  let files =
    [ ("main.clm", {|int f(int n) {
    int m = n;
    return m +;
|}) ]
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
