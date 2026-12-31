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

let%expect_test "in the body of a functor" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module pick(elem : Ord) {
    elem::Key larger(elem::Key a, elem::Key b) {
        elem::Key best = a;
        if (elem::compare(b, a) > 0) best = b;
        return best;
    }
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "best;";
      place "main.clm" "a;";
      place "main.clm" "compare(b";
      place "main.clm" "pick(";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    best; -> Key best
    a; -> Key a
    compare(b -> int compare(Key, Key)
    pick( -> nothing
    best; -> main.clm:8:19-8:23
    a; -> main.clm:7:32-7:33
    compare(b -> main.clm:3:9-3:16
    pick( -> nothing
    |}]

let%expect_test "in a functor that a functor of a parameter makes" =
  let files =
    [
      ( "main.clm",
        {|module sigs = #include "sigs";
module coll = #include "coll";
module int_key = #include "int_key";

module use(c : sigs::Makes) {
    module pick = c::outer;
    module a = c::outer(int_key);
}

module u = use(coll);
module picked = u::pick(int_key);
module by_pick = picked::inner(int_key);
module by_module = u::a::inner(int_key);

int f() { return by_pick::count(1) + by_module::count(2); }
|}
      );
      ( "sigs.clm",
        {|module type Any { type Key; }

module type Makes {
    module outer(elem : Any) : {
        module inner(other : Any) : { int count(int start); };
    };
}
|}
      );
      ( "coll.clm",
        {|module sigs = #include "sigs";

module outer(e : sigs::Any) {
    module inner(o : sigs::Any) {
        int count(int start) { return start; }
    }
}
|}
      );
      ("int_key.clm", "type Key = int;\n");
    ]
  in
  let places = [ place "main.clm" "count(1"; place "main.clm" "count(2" ] in
  hover files places;
  definition files places;
  declaration files places;
  [%expect
    {|
    count(1 -> int count(int)
    count(2 -> int count(int)
    count(1 -> coll.clm:5:13-5:18
    count(2 -> coll.clm:5:13-5:18
    count(1 -> sigs.clm:5:43-5:48
    count(2 -> sigs.clm:5:43-5:48
    |}]

let%expect_test "in a module of a module with a module type" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module type S {
    module order : Ord;
}

module a = #include "a";
module s : S = a;

void f(s::order::Key* k) {}
|}
      );
      ("a.clm", "module order = #include \"int_ord\";\n");
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places = [ place "main.clm" "order::Key"; place "main.clm" "Key* k)" ] in
  hover files places;
  definition files places;
  [%expect
    {|
    order::Key -> module s::order
    Key* k) -> type Key;
    order::Key -> int_ord.clm:1:1-1:1
    Key* k) -> int_ord.clm:1:6-1:9
    |}]

let%expect_test "in what a functor makes" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    module own : Ord = elem;

    int next(Cell* c) { return 1; }
}

module int_ord = #include "int_ord";
module b = cell(int_ord);

int f(b::Cell* c, b::own::Key* k) { return b::next(c) + c.key; }
|}
      );
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "b::Cell";
      place "main.clm" "Cell* c, b";
      place "main.clm" "Key* k";
      place "main.clm" "next(c)";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    b::Cell -> module b
    Cell* c, b -> type Cell = struct {
        int key;
    };
    Key* k -> type Key;
    next(c) -> int next(Cell*)
    b::Cell -> main.clm:13:8-13:9
    Cell* c, b -> main.clm:6:10-6:14
    Key* k -> int_ord.clm:1:6-1:9
    next(c) -> main.clm:9:9-9:13
    |}]

let%expect_test "in a functor with a module type, and in what it makes" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module type CellOf {
    type Key;
    type Cell;
    type Pair = struct { Cell* a; };

    module order : Ord;

    Cell* first(Pair* pair);
}

module cell(elem : Ord) : CellOf<Key = elem::Key> {
    type Key = elem::Key;
    type Cell = struct { Key*? key; };

    module order = elem;

    Cell* chosen(Pair* two) { return two.a; }

    Cell* first(Pair* pair) { return chosen(pair); }
}

module int_ord = #include "int_ord";
module b = cell(int_ord);

b::Cell* f(b::Pair* pair, b::order::Key* k) { return b::first(pair); }
|}
      );
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "elem::Key>";
      place "main.clm" "Key> {";
      place "main.clm" "Pair* two";
      place "main.clm" "Cell* f(b";
      place "main.clm" "Pair* pair, b";
      place "main.clm" "order::Key* k";
      place "main.clm" "Key* k)";
      place "main.clm" "first(pair)";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    elem::Key> -> module elem
    Key> { -> type Key;
    Pair* two -> type Pair = struct {
        Cell* a;
    };
    Cell* f(b -> type Cell;
    Pair* pair, b -> type Pair = struct {
        Cell* a;
    };
    order::Key* k -> module b::order
    Key* k) -> type Key;
    first(pair) -> Cell* first(Pair*)
    elem::Key> -> main.clm:15:13-15:17
    Key> { -> main.clm:2:10-2:13
    Pair* two -> main.clm:8:10-8:14
    Cell* f(b -> main.clm:17:10-17:14
    Pair* pair, b -> main.clm:8:10-8:14
    order::Key* k -> int_ord.clm:1:1-1:1
    Key* k) -> int_ord.clm:1:6-1:9
    first(pair) -> main.clm:23:11-23:16
    |}]

let%expect_test "in what the functor of another file makes" =
  let files =
    [
      ( "main.clm",
        {|module coll = #include "coll";
module int_ord = #include "int_ord";
module b = coll::cell(int_ord);
module other = coll::cell;
module c = other(b::own);
module again = b;

int f(b::Cell* c, b::own::Key* k) { return b::own::compare(1, 2); }
int g(b::copy::Key k) { return b::copy::compare(k, 2); }
|}
      );
      ( "coll.clm",
        {|module type Ord {
    type Key;
    int compare(int a, int b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    module own : Ord = elem;
    module copy = elem;
}
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "coll::cell(";
      place "main.clm" "cell(int_ord)";
      place "main.clm" "int_ord);";
      place "main.clm" "cell;";
      place "main.clm" "other(";
      place "main.clm" "own);";
      place "main.clm" "b;";
      place "main.clm" "Cell* c, b";
      place "main.clm" "own::compare";
      place "main.clm" "compare(1";
      place "main.clm" "copy::Key k)";
      place "main.clm" "Key k)";
      place "main.clm" "compare(k";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    coll::cell( -> module coll
    cell(int_ord) -> module cell(elem : Ord)
    int_ord); -> module int_ord
    cell; -> module cell(elem : Ord)
    other( -> module cell(elem : Ord)
    own); -> module b::own
    b; -> module b
    Cell* c, b -> type Cell = struct {
        int key;
    };
    own::compare -> module b::own
    compare(1 -> int compare(int, int)
    copy::Key k) -> module b::copy
    Key k) -> type Key = int;
    compare(k -> int compare(int, int)
    coll::cell( -> coll.clm:1:1-1:1
    cell(int_ord) -> coll.clm:6:8-6:12
    int_ord); -> int_ord.clm:1:1-1:1
    cell; -> coll.clm:6:8-6:12
    other( -> coll.clm:6:8-6:12
    own); -> int_ord.clm:1:1-1:1
    b; -> main.clm:3:8-3:9
    Cell* c, b -> coll.clm:7:10-7:14
    own::compare -> int_ord.clm:1:1-1:1
    compare(1 -> int_ord.clm:3:5-3:12
    copy::Key k) -> int_ord.clm:1:1-1:1
    Key k) -> int_ord.clm:1:6-1:9
    compare(k -> int_ord.clm:3:5-3:12
    |}]

let%expect_test "in what a functor makes in its body" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
}

module sorted(elem : Ord) {
    type Set = struct { elem::Key* key; };

    int size(Set* set) { return 1; }
}

module map(elem : Ord) {
    module keys = sorted(elem);

    int size(keys::Set* k) { return keys::size(k); }
}

module int_ord = #include "int_ord";
module a = map(int_ord);

int f(a::keys::Set* o) { return a::keys::size(o); }
|}
      );
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "Set* k)";
      place "main.clm" "size(k)";
      place "main.clm" "keys::Set* o)";
      place "main.clm" "Set* o)";
      place "main.clm" "keys::size(o)";
      place "main.clm" "size(o)";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    Set* k) -> type Set = struct {
        Key* key;
    };
    size(k) -> int size(Set*)
    keys::Set* o) -> module a::keys
    Set* o) -> type Set = struct {
        int* key;
    };
    keys::size(o) -> module a::keys
    size(o) -> int size(Set*)
    Set* k) -> main.clm:6:10-6:13
    size(k) -> main.clm:8:9-8:13
    keys::Set* o) -> main.clm:12:12-12:16
    Set* o) -> main.clm:6:10-6:13
    keys::size(o) -> main.clm:12:12-12:16
    size(o) -> main.clm:8:9-8:13
    |}]

let%expect_test "in a functor in a functor, and in what it makes" =
  let main =
    {|module coll = #include "coll";
module int_ord = #include "int_ord";
module a = coll::outer(int_ord);
module p = a::inner(int_ord);
int main() {
    p::Pair pair = { { 1 }, 2 };
    return p::bump(&pair) + a::own::bump(&pair) + a::count;
}
|}
  in
  let coll =
    {|module type Ord { type Key; }
module outer(elem : Ord) {
    type Id = struct { elem::Key key; };
    int count = 0;
    module inner(other : Ord) {
        type Pair = struct { Id id; other::Key value; };
        int bump(Pair* pair) { return ++count; }
    }
    module own = inner(elem);
}
|}
  in
  let files =
    [
      ("main.clm", main);
      ("coll.clm", coll);
      ("int_ord.clm", "type Key = int;\n");
    ]
  in
  let places =
    [
      place "main.clm" "inner(int_ord)";
      place "main.clm" "Pair pair";
      place "main.clm" "bump(&pair) + a::own";
      place "main.clm" "own::bump";
      place "main.clm" "bump(&pair) + a::count";
      place "main.clm" "count;";
      place "coll.clm" "Id id";
      place "coll.clm" "other::Key";
      place "coll.clm" "Key value";
      place "coll.clm" "count; }";
      place "coll.clm" "inner(elem)";
      place "coll.clm" "elem);";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    inner(int_ord) -> module inner(other : Ord)
    Pair pair -> type Pair = struct {
        Id id;
        int value;
    };
    bump(&pair) + a::own -> int bump(Pair*)
    own::bump -> module a::own
    bump(&pair) + a::count -> int bump(Pair*)
    count; -> int count
    Id id -> type Id = struct {
        Key key;
    };
    other::Key -> module other
    Key value -> type Key;
    count; } -> int count
    inner(elem) -> module inner(other : Ord)
    elem); -> module elem
    inner(int_ord) -> coll.clm:5:12-5:17
    Pair pair -> coll.clm:6:14-6:18
    bump(&pair) + a::own -> coll.clm:7:13-7:17
    own::bump -> coll.clm:9:12-9:15
    bump(&pair) + a::count -> coll.clm:7:13-7:17
    count; -> coll.clm:4:9-4:14
    Id id -> coll.clm:3:10-3:12
    other::Key -> coll.clm:5:18-5:23
    Key value -> coll.clm:1:24-1:27
    count; } -> coll.clm:4:9-4:14
    inner(elem) -> coll.clm:5:12-5:17
    elem); -> coll.clm:2:14-2:18
    |}]

let%expect_test "a functor that a module type declares" =
  let files =
    [
      ( "main.clm",
        {|module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";
module c : sigs::Collections = coll;
module a = c::max(int_ord);

int f(a::Held* h) { return a::max(1, 2); }
|}
      );
      ( "sigs.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
    Key max(Key a, Key b);
}
module type Collections {
    module max(elem : Ord) : MaxOf<Key = elem::Key>;
}
|}
      );
      ( "coll.clm",
        {|module sigs = #include "sigs";
module max(e : sigs::Ord) {
    type Key = e::Key;
    type Held = struct { int n; };
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
}
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "max(int_ord)";
      place "main.clm" "Held*";
      place "main.clm" "max(1";
      place "sigs.clm" "elem::Key>";
      place "sigs.clm" "Key>;";
    ]
  in
  hover files places;
  [%expect
    {|
    max(int_ord) -> module max(elem : Ord)
    Held* -> type Held;
    max(1 -> int max(int, int)
    elem::Key> -> module elem
    Key>; -> type Key;
    |}];
  definition files places;
  [%expect
    {|
    max(int_ord) -> coll.clm:2:8-2:11
    Held* -> coll.clm:4:10-4:14
    max(1 -> coll.clm:5:9-5:12
    elem::Key> -> sigs.clm:11:16-11:20
    Key>; -> sigs.clm:2:10-2:13
    |}]

let%expect_test "a functor of a parameter" =
  let files =
    [
      ( "main.clm",
        {|module sigs = #include "sigs";
module coll = #include "coll";
module int_ord = #include "int_ord";
module use(c : sigs::Collections) {
    module ints = c::max(int_ord);
    module pick = c::max;
    ints::Held* same(ints::Held* held) { return held; }
}
module a = use(coll);
module picked = a::pick(int_ord);

int f(a::ints::Held* h) { return a::ints::max(1, 2) + picked::max(3, 4); }
|}
      );
      ( "sigs.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
    Key max(Key a, Key b);
}
module type Collections {
    module max(elem : Ord) : MaxOf<Key = elem::Key>;
}
|}
      );
      ( "coll.clm",
        {|module sigs = #include "sigs";
module max(e : sigs::Ord) {
    type Key = e::Key;
    type Held = struct { int n; };
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
}
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "max(int_ord)";
      place "main.clm" "max;";
      place "main.clm" "Held* same";
      place "main.clm" "pick(int_ord)";
      place "main.clm" "Held* h)";
      place "main.clm" "max(1";
      place "main.clm" "max(3";
    ]
  in
  hover files places;
  [%expect
    {|
    max(int_ord) -> module max(elem : Ord)
    max; -> module max(elem : Ord)
    Held* same -> type Held;
    pick(int_ord) -> module max(elem : Ord)
    Held* h) -> type Held = struct {
        int n;
    };
    max(1 -> int max(int, int)
    max(3 -> int max(int, int)
    |}];
  definition files places;
  [%expect
    {|
    max(int_ord) -> sigs.clm:11:12-11:15
    max; -> sigs.clm:11:12-11:15
    Held* same -> sigs.clm:7:10-7:14
    pick(int_ord) -> coll.clm:2:8-2:11
    Held* h) -> coll.clm:4:10-4:14
    max(1 -> coll.clm:5:9-5:12
    max(3 -> coll.clm:5:9-5:12
    |}]

let%expect_test "a functor that an interface declares" =
  let files =
    [
      ( "main.clm",
        {|module coll = #include "coll";
module int_ord = #include "int_ord";
module b = coll::max(int_ord);

int f(b::Held* h) { return b::max(1, 2); }
|}
      );
      ( "coll.clmi",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}
module type MaxOf {
    type Key;
    type Held;
    Key max(Key a, Key b);
}
module max(elem : Ord) : MaxOf<Key = elem::Key>;
|}
      );
      ( "coll.clm",
        {|module int_ord = #include "int_ord";
module max(e : Ord) : MaxOf<Key = e::Key> {
    type Key = e::Key;
    type Held = struct { int n; };
    Key max(Key a, Key b) { return e::compare(a, b) > 0 ? a : b; }
}
module own = max(int_ord);
|}
      );
      ( "int_ord.clm",
        "type Key = int;\n\nint compare(int a, int b) { return a - b; }\n" );
    ]
  in
  let places =
    [
      place "main.clm" "max(int_ord)";
      place "main.clm" "Held*";
      place "main.clm" "max(1";
      place "coll.clmi" "Ord) :";
      place "coll.clmi" "elem::Key>";
      place "coll.clmi" "Key>;";
      place "coll.clm" "Ord) :";
      place "coll.clm" "e::Key>";
      place "coll.clm" "Key> {";
      place "coll.clm" "e::Key;";
      place "coll.clm" "compare(a";
      place "coll.clm" "Key a, Key b)";
      place "coll.clm" "max(Key";
      place "coll.clm" "max(int_ord)";
    ]
  in
  hover files places;
  [%expect
    {|
    max(int_ord) -> module max(elem : Ord)
    Held* -> type Held;
    max(1 -> int max(int, int)
    Ord) : -> module type Ord
    elem::Key> -> module elem
    Key>; -> type Key;
    Ord) : -> module type Ord
    e::Key> -> module e
    Key> { -> type Key;
    e::Key; -> module e
    compare(a -> int compare(Key, Key)
    Key a, Key b) -> type Key = e::Key;
    max(Key -> Key max(Key, Key)
    max(int_ord) -> module max(e : Ord)
    |}];
  declaration files places;
  [%expect
    {|
    max(int_ord) -> coll.clmi:10:8-10:11
    Held* -> coll.clmi:7:10-7:14
    max(1 -> coll.clmi:8:9-8:12
    Ord) : -> coll.clmi:1:13-1:16
    elem::Key> -> coll.clmi:10:12-10:16
    Key>; -> coll.clmi:2:10-2:13
    Ord) : -> coll.clmi:1:13-1:16
    e::Key> -> coll.clm:2:12-2:13
    Key> { -> coll.clmi:2:10-2:13
    e::Key; -> coll.clm:2:12-2:13
    compare(a -> coll.clmi:3:9-3:16
    Key a, Key b) -> coll.clm:3:10-3:13
    max(Key -> coll.clm:5:9-5:12
    max(int_ord) -> coll.clmi:10:8-10:11
    |}];
  definition files places;
  [%expect
    {|
    max(int_ord) -> coll.clm:2:8-2:11
    Held* -> coll.clm:4:10-4:14
    max(1 -> coll.clm:5:9-5:12
    Ord) : -> coll.clmi:1:13-1:16
    elem::Key> -> coll.clmi:10:12-10:16
    Key>; -> coll.clmi:2:10-2:13
    Ord) : -> coll.clmi:1:13-1:16
    e::Key> -> coll.clm:2:12-2:13
    Key> { -> coll.clmi:2:10-2:13
    e::Key; -> coll.clm:2:12-2:13
    compare(a -> coll.clmi:3:9-3:16
    Key a, Key b) -> coll.clm:3:10-3:13
    max(Key -> coll.clm:5:9-5:12
    max(int_ord) -> coll.clm:2:8-2:11
    |}]

let%expect_test "a name in a functor hides one of the file" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module elem = #include "int_ord";
type Cell = int;
int checks = 7;

module cell(elem : Ord, same : Ord<Key = elem::Key>) {
    type Cell = struct { elem::Key key; };
    int checks = 0;
    module copy = elem;
    bool holds(Cell* c, copy::Key k) {
        checks++;
        return elem::compare(c.key, k) == 0;
    }
}

int after(Cell c) { return c + checks + elem::compare(1, 2); }
|}
      );
      ( "int_ord.clm",
        {|type Key = int;
int compare(int a, int b) { return a - b; }
|} );
    ]
  in
  let places =
    [
      place "main.clm" "elem::Key>";
      place "main.clm" "elem::Key key";
      place "main.clm" "Cell* c";
      place "main.clm" "copy::Key k";
      place "main.clm" "Key k)";
      place "main.clm" "copy = elem";
      place "main.clm" "checks++";
      place "main.clm" "elem::compare(c";
      place "main.clm" "Cell c";
      place "main.clm" "elem::compare(1";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    elem::Key> -> module elem
    elem::Key key -> module elem
    Cell* c -> type Cell = struct {
        Key key;
    };
    copy::Key k -> module copy
    Key k) -> type Key;
    copy = elem -> module copy
    checks++ -> int checks
    elem::compare(c -> module elem
    Cell c -> type Cell = int;
    elem::compare(1 -> module int_ord
    elem::Key> -> main.clm:10:13-10:17
    elem::Key key -> main.clm:10:13-10:17
    Cell* c -> main.clm:11:10-11:14
    copy::Key k -> main.clm:10:13-10:17
    Key k) -> main.clm:2:10-2:13
    copy = elem -> main.clm:10:13-10:17
    checks++ -> main.clm:12:9-12:15
    elem::compare(c -> main.clm:10:13-10:17
    Cell c -> main.clm:7:6-7:10
    elem::compare(1 -> int_ord.clm:1:1-1:1
    |}]

let%expect_test "a module with a module type, and what is in it" =
  let files =
    [
      ( "main.clm",
        {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module int_ord = #include "int_ord";
module s : Ord = int_ord;
module ints : Ord<Key = int> = int_ord;

int f(s::Key* k) { return ints::compare(1, 2); }

module cell(elem : Ord) {
    int g(elem::Key* k) { return 0; }
}
|}
      );
      ( "int_ord.clm",
        {|type Key = int;
int compare(int a, int b) { return a - b; }
|} );
    ]
  in
  let places =
    [
      place "main.clm" "s::Key";
      place "main.clm" "Key* k) { return ints";
      place "main.clm" "ints::compare";
      place "main.clm" "compare(1";
      place "main.clm" "elem::Key";
      place "main.clm" "Key* k) { return 0";
      place "main.clm" "Key;";
    ]
  in
  hover files places;
  declaration files places;
  definition files places;
  [%expect
    {|
    s::Key -> module s
    Key* k) { return ints -> type Key;
    ints::compare -> module ints
    compare(1 -> int compare(int, int)
    elem::Key -> module elem
    Key* k) { return 0 -> type Key;
    Key; -> type Key;
    s::Key -> main.clm:7:8-7:9
    Key* k) { return ints -> main.clm:2:10-2:13
    ints::compare -> main.clm:8:8-8:12
    compare(1 -> main.clm:3:9-3:16
    elem::Key -> main.clm:12:13-12:17
    Key* k) { return 0 -> main.clm:2:10-2:13
    Key; -> main.clm:2:10-2:13
    s::Key -> int_ord.clm:1:1-1:1
    Key* k) { return ints -> int_ord.clm:1:6-1:9
    ints::compare -> int_ord.clm:1:1-1:1
    compare(1 -> int_ord.clm:2:5-2:12
    elem::Key -> main.clm:12:13-12:17
    Key* k) { return 0 -> main.clm:2:10-2:13
    Key; -> main.clm:2:10-2:13
    |}]

let%expect_test "a module type, where a module is given one" =
  let files =
    [
      ( "ord.clm",
        {|module type Ord {
    type Key;
    int compare(Key* a, Key* b);
    module type Step { int by; }
}
|}
      );
      ( "main.clm",
        {|module ord = #include "ord";

module type Counter {
    type T;
    int next(T* t);
}

module type Again = Counter;
module type Ints = ord::Ord<Key = int>;

module one : Counter {
    type T = int;

    int next(T* t) { return *t; }
}

module two : Again = one;
module three : Counter<T = one::T> = one;

module box(elem : ord::Ord, ints : Ints) {
    module type Held {
        type Item;
        Item* item(elem::Key* key);
    }

    module inner : Held<Item = elem::Key> {
        type Item = elem::Key;

        Item* item(elem::Key* key) { return key; }
    }

    module step : elem::Step {
        int by = 1;
    }
}

module type Outer {
    module type In { type Id; }
    module deep : In;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "Counter {";
      place "main.clm" "T* t";
      place "main.clm" "Again";
      place "main.clm" "Counter;";
      place "main.clm" "Ints";
      place "main.clm" "ord::Ord<";
      place "main.clm" "Ord<";
      place "main.clm" "Key = int";
      place "main.clm" "int>";
      place "main.clm" "Counter {" ~nth:1;
      place "main.clm" "Again" ~nth:1;
      place "main.clm" "Counter<";
      place "main.clm" "T = one";
      place "main.clm" "one::T>";
      place "main.clm" "T>";
      place "main.clm" "Ord,";
      place "main.clm" "Ints)";
      place "main.clm" "Held {";
      place "main.clm" "Item;";
      place "main.clm" "Held<";
      place "main.clm" "Item = elem::Key>";
      place "main.clm" "elem::Key>";
      place "main.clm" "Key>";
      place "main.clm" "Step";
      place "main.clm" "In;";
    ]
  in
  hover files places;
  [%expect
    {|
    Counter { -> module type Counter
    T* t -> type T;
    Again -> module type Counter
    Counter; -> module type Counter
    Ints -> module type Ints
    ord::Ord< -> module ord
    Ord< -> module type Ord
    Key = int -> type Key;
    int> -> nothing
    Counter { -> module type Counter
    Again -> module type Counter
    Counter< -> module type Counter
    T = one -> type T;
    one::T> -> module one
    T> -> type T;
    Ord, -> module type Ord
    Ints) -> module type Ints
    Held { -> module type Held
    Item; -> type Item;
    Held< -> module type Held
    Item = elem::Key> -> type Item;
    elem::Key> -> module elem
    Key> -> type Key;
    Step -> module type Step
    In; -> module type In
    |}];
  definition files places;
  [%expect
    {|
    Counter { -> main.clm:3:13-3:20
    T* t -> main.clm:4:10-4:11
    Again -> main.clm:3:13-3:20
    Counter; -> main.clm:3:13-3:20
    Ints -> main.clm:9:13-9:17
    ord::Ord< -> ord.clm:1:1-1:1
    Ord< -> ord.clm:1:13-1:16
    Key = int -> ord.clm:2:10-2:13
    int> -> nothing
    Counter { -> main.clm:3:13-3:20
    Again -> main.clm:3:13-3:20
    Counter< -> main.clm:3:13-3:20
    T = one -> main.clm:4:10-4:11
    one::T> -> main.clm:11:8-11:11
    T> -> main.clm:12:10-12:11
    Ord, -> ord.clm:1:13-1:16
    Ints) -> main.clm:9:13-9:17
    Held { -> main.clm:21:17-21:21
    Item; -> main.clm:22:14-22:18
    Held< -> main.clm:21:17-21:21
    Item = elem::Key> -> main.clm:22:14-22:18
    elem::Key> -> main.clm:20:12-20:16
    Key> -> ord.clm:2:10-2:13
    Step -> ord.clm:4:17-4:21
    In; -> main.clm:38:17-38:19
    |}]

let%expect_test "a module that a module type declares" =
  let files =
    [
      ( "main.clm",
        {|module type Any { type Key; }

module type Has {
    module inner : Any;
    module both : { module deep : Any; };
    inner::Key first();
}

module cell(elem : Has) {
    module copy = elem::inner;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "module inner";
      place "main.clm" "inner : Any";
      place "main.clm" "both";
      place "main.clm" "deep";
      place "main.clm" "inner::Key";
      place "main.clm" "inner;";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    module inner -> module inner
    inner : Any -> module inner
    both -> module both
    deep -> module deep
    inner::Key -> module inner
    inner; -> module elem::inner
    module inner -> main.clm:4:12-4:17
    inner : Any -> main.clm:4:12-4:17
    both -> main.clm:5:12-5:16
    deep -> main.clm:5:28-5:32
    inner::Key -> main.clm:4:12-4:17
    inner; -> main.clm:4:12-4:17
    |}]

let%expect_test "a second name of a module in what functors make" =
  let files =
    [
      ( "main.clm",
        {|module type Any {
    type Key;
    int size();
}

module type Has {
    module inner : Any;
    type Tag;
}

module keys {
    type Key = int;
    int size() {
        return 4;
    }
}

module has {
    module inner {
        type Key = long;
        int size() {
            return 8;
        }
    }
    type Tag = char;
}

module sealed(elem : Any) {
    module copy : Any = elem;
}

module of_inner(elem : Has) {
    module copy = elem::inner;
    module whole = elem;
}

module wrap(elem : Any) {
    module in {
        module copy = elem;
    }
    type Key = elem::Key;
    int size() {
        return elem::size() + 1;
    }
}

module two(left : Any, right : Any) {
    module first = left;
    module second = right;
}

module s = sealed(keys);
module i = of_inner(has);
module w = wrap(keys);
module ww = wrap(w);
module t = two(keys, has::inner);
module tt = two(w, i::copy);

int main() {
    i::copy::Key a = 0;
    i::whole::inner::Key b = 0;
    i::whole::Tag c = 0;
    w::in::copy::Key d = 0;
    ww::in::copy::Key e = 0;
    ww::Key f = 0;
    t::first::Key m = 0;
    t::second::Key n = 0;
    tt::first::Key o = 0;
    tt::second::Key p = 0;
    return (int)(a + b + c + d + e + f + m + n + o + p) + s::copy::size() + tt::first::size() + tt::second::size();
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "module inner : Any";
      place "main.clm" "copy : Any";
      place "main.clm" "inner;";
      place "main.clm" "whole = ";
      place "main.clm" "right;";
      place "main.clm" "copy::Key a";
      place "main.clm" "Key a";
      place "main.clm" "whole::inner";
      place "main.clm" "inner::Key b";
      place "main.clm" "Key b";
      place "main.clm" "whole::Tag";
      place "main.clm" "Tag c";
      place "main.clm" "in::copy::Key d";
      place "main.clm" "copy::Key d";
      place "main.clm" "Key d";
      place "main.clm" "copy::Key e";
      place "main.clm" "Key e";
      place "main.clm" "Key f";
      place "main.clm" "first::Key m";
      place "main.clm" "Key m";
      place "main.clm" "second::Key n";
      place "main.clm" "Key n";
      place "main.clm" "first::Key o";
      place "main.clm" "Key o";
      place "main.clm" "second::Key p";
      place "main.clm" "Key p";
      place "main.clm" "copy::size";
      place "main.clm" "size() + tt::first";
      place "main.clm" "size() + tt::second";
    ]
  in
  hover files places;
  definition files places;
  declaration files places;
  [%expect
    {|
    module inner : Any -> module inner
    copy : Any -> module copy
    inner; -> module elem::inner
    whole =  -> module whole
    right; -> module right
    copy::Key a -> module i::copy
    Key a -> type Key = long;
    whole::inner -> module i::whole
    inner::Key b -> module i::whole::inner
    Key b -> type Key = long;
    whole::Tag -> module i::whole
    Tag c -> type Tag = char;
    in::copy::Key d -> module w::in
    copy::Key d -> module w::in::copy
    Key d -> type Key = int;
    copy::Key e -> module ww::in::copy
    Key e -> type Key = int;
    Key f -> type Key = int;
    first::Key m -> module t::first
    Key m -> type Key = int;
    second::Key n -> module t::second
    Key n -> type Key = long;
    first::Key o -> module tt::first
    Key o -> type Key = int;
    second::Key p -> module tt::second
    Key p -> type Key = long;
    copy::size -> module s::copy
    size() + tt::first -> int size()
    size() + tt::second -> int size()
    module inner : Any -> main.clm:7:12-7:17
    copy : Any -> main.clm:28:15-28:19
    inner; -> main.clm:7:12-7:17
    whole =  -> main.clm:32:17-32:21
    right; -> main.clm:47:24-47:29
    copy::Key a -> main.clm:19:12-19:17
    Key a -> main.clm:20:14-20:17
    whole::inner -> main.clm:18:8-18:11
    inner::Key b -> main.clm:19:12-19:17
    Key b -> main.clm:20:14-20:17
    whole::Tag -> main.clm:18:8-18:11
    Tag c -> main.clm:25:10-25:13
    in::copy::Key d -> main.clm:38:12-38:14
    copy::Key d -> main.clm:11:8-11:12
    Key d -> main.clm:12:10-12:13
    copy::Key e -> main.clm:54:8-54:9
    Key e -> main.clm:41:10-41:13
    Key f -> main.clm:41:10-41:13
    first::Key m -> main.clm:11:8-11:12
    Key m -> main.clm:12:10-12:13
    second::Key n -> main.clm:19:12-19:17
    Key n -> main.clm:20:14-20:17
    first::Key o -> main.clm:54:8-54:9
    Key o -> main.clm:41:10-41:13
    second::Key p -> main.clm:19:12-19:17
    Key p -> main.clm:20:14-20:17
    copy::size -> main.clm:11:8-11:12
    size() + tt::first -> main.clm:13:9-13:13
    size() + tt::second -> main.clm:42:9-42:13
    module inner : Any -> main.clm:7:12-7:17
    copy : Any -> main.clm:29:12-29:16
    inner; -> main.clm:7:12-7:17
    whole =  -> main.clm:34:12-34:17
    right; -> main.clm:47:24-47:29
    copy::Key a -> main.clm:33:12-33:16
    Key a -> main.clm:20:14-20:17
    whole::inner -> main.clm:34:12-34:17
    inner::Key b -> main.clm:7:12-7:17
    Key b -> main.clm:20:14-20:17
    whole::Tag -> main.clm:34:12-34:17
    Tag c -> main.clm:25:10-25:13
    in::copy::Key d -> main.clm:38:12-38:14
    copy::Key d -> main.clm:39:16-39:20
    Key d -> main.clm:12:10-12:13
    copy::Key e -> main.clm:39:16-39:20
    Key e -> main.clm:41:10-41:13
    Key f -> main.clm:41:10-41:13
    first::Key m -> main.clm:48:12-48:17
    Key m -> main.clm:12:10-12:13
    second::Key n -> main.clm:49:12-49:18
    Key n -> main.clm:20:14-20:17
    first::Key o -> main.clm:48:12-48:17
    Key o -> main.clm:41:10-41:13
    second::Key p -> main.clm:49:12-49:18
    Key p -> main.clm:20:14-20:17
    copy::size -> main.clm:29:12-29:16
    size() + tt::first -> main.clm:3:9-3:13
    size() + tt::second -> main.clm:42:9-42:13
    |}]

let%expect_test "what a module that is declared further down has" =
  let files =
    [
      ( "main.clm",
        {|module type Any { type Key; }

module cell(elem : Any) {
    type Cell = struct { elem::Key key; };
}

module ints {
    type Key = int;
}

module top(elem : Any) {
    module inner {
        module own = cell(ints);

        type Both = struct { own::Cell first; late::Cell second; };

        late::Cell* none(late::Cell* cell) {
            late::Cell copy = *cell;
            return cell;
        }
    }

    module late = cell(elem);
}

module x = top(ints);
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "own::Cell";
      place "main.clm" "Cell first";
      place "main.clm" "late::Cell second";
      place "main.clm" "Cell second";
      place "main.clm" "Cell* none";
      place "main.clm" "Cell copy";
    ]
  in
  hover files places;
  [%expect
    {|
    own::Cell -> module inner::own
    Cell first -> type Cell = struct {
        int key;
    };
    late::Cell second -> module late
    Cell second -> type Cell = struct {
        Key key;
    };
    Cell* none -> type Cell = struct {
        Key key;
    };
    Cell copy -> type Cell = struct {
        Key key;
    };
    |}];
  definition files places;
  [%expect
    {|
    own::Cell -> main.clm:13:16-13:19
    Cell first -> main.clm:4:10-4:14
    late::Cell second -> main.clm:23:12-23:16
    Cell second -> main.clm:4:10-4:14
    Cell* none -> main.clm:4:10-4:14
    Cell copy -> main.clm:4:10-4:14
    |}]

let%expect_test "in a module that is written in the file" =
  let files =
    [
      ( "main.clm",
        {|module type Any {
    type Key;
}

module elem = #include "a";

module outer {
    module elem {
        type Key = int;
    }

    type Pair = struct { elem::Key a; };

    int count = 0;

    module deep {
        int first(Pair pair) {
            count++;
            return pair.a;
        }
    }

    module cell(arg : Any) {
        int go(arg::Key* key, Pair* pair) { return count; }
    }
}

int f(outer::Pair pair, elem::Key* key) {
    outer::count = 1;
    return outer::deep::first(pair) + outer::elem::three;
}

module made = outer::cell(elem);
int g() { return made::go(nullptr, nullptr); }
|}
      );
      ("a.clm", "type Key = char;\n");
    ]
  in
  let places =
    [
      place "main.clm" "outer {";
      place "main.clm" "module elem {";
      place "main.clm" "elem {";
      place "main.clm" "Pair = struct";
      place "main.clm" "elem::Key a";
      place "main.clm" "Key a;";
      place "main.clm" "Pair pair) {\n            count";
      place "main.clm" "count = 0";
      place "main.clm" "first(Pair";
      place "main.clm" "count++";
      place "main.clm" "deep {";
      place "main.clm" "}\n    }\n\n    module cell";
      place "main.clm" "Key* key, Pair*";
      place "main.clm" "Pair* pair)";
      place "main.clm" "count; }";
      place "main.clm" "outer::Pair";
      place "main.clm" "Pair pair, elem";
      place "main.clm" "elem::Key* key)";
      place "main.clm" "Key* key) {\n    outer";
      place "main.clm" "count = 1";
      place "main.clm" "deep::first";
      place "main.clm" "first(pair)";
      place "main.clm" "elem::three";
      place "main.clm" "cell(elem)";
      place "main.clm" "go(nullptr";
    ]
  in
  hover files places;
  definition files places;
  [%expect
    {|
    outer { -> module outer
    module elem { -> module outer::elem
    elem { -> module outer::elem
    Pair = struct -> type Pair = struct {
        int a;
    };
    elem::Key a -> module outer::elem
    Key a; -> type Key = int;
    Pair pair) {
                count -> type Pair = struct {
        int a;
    };
    count = 0 -> int count
    first(Pair -> int first(Pair)
    count++ -> int count
    deep { -> module outer::deep
    }
        }

        module cell -> nothing
    Key* key, Pair* -> type Key;
    Pair* pair) -> type Pair = struct {
        int a;
    };
    count; } -> int count
    outer::Pair -> module outer
    Pair pair, elem -> type Pair = struct {
        int a;
    };
    elem::Key* key) -> module a
    Key* key) {
        outer -> type Key = char;
    count = 1 -> int count
    deep::first -> module outer::deep
    first(pair) -> int first(Pair)
    elem::three -> module outer::elem
    cell(elem) -> module cell(arg : Any)
    go(nullptr -> int go(char*, Pair*)
    outer { -> main.clm:7:8-7:13
    module elem { -> main.clm:8:12-8:16
    elem { -> main.clm:8:12-8:16
    Pair = struct -> main.clm:12:10-12:14
    elem::Key a -> main.clm:8:12-8:16
    Key a; -> main.clm:9:14-9:17
    Pair pair) {
                count -> main.clm:12:10-12:14
    count = 0 -> main.clm:14:9-14:14
    first(Pair -> main.clm:17:13-17:18
    count++ -> main.clm:14:9-14:14
    deep { -> main.clm:16:12-16:16
    }
        }

        module cell -> nothing
    Key* key, Pair* -> main.clm:2:10-2:13
    Pair* pair) -> main.clm:12:10-12:14
    count; } -> main.clm:14:9-14:14
    outer::Pair -> main.clm:7:8-7:13
    Pair pair, elem -> main.clm:12:10-12:14
    elem::Key* key) -> a.clm:1:1-1:1
    Key* key) {
        outer -> a.clm:1:6-1:9
    count = 1 -> main.clm:14:9-14:14
    deep::first -> main.clm:16:12-16:16
    first(pair) -> main.clm:17:13-17:18
    elem::three -> main.clm:8:12-8:16
    cell(elem) -> main.clm:23:12-23:16
    go(nullptr -> main.clm:24:13-24:15
    |}]

let%expect_test "in a module with a body and a module type" =
  let files =
    [
      ( "main.clm",
        {|module type Stack {
    type Item;
    Item* top();
}

module stack : Stack {
    type Item = struct { int value; };

    Item kept = { 0 };

    Item* top() { return &kept; }

    Item* same() { return top(); }
}

int f(stack::Item* item) { return item == stack::top() ? 1 : 0; }

module holds(elem : Stack) {
    module inner {
        int go(elem::Item* item) { return 1; }
    }

    module shown : Stack {
        type Item = elem::Item*;

        Item kept = elem::top();

        Item* top() { return &kept; }
    }
}

module ints {
    type Item = int;

    Item kept = 1;

    Item* top() { return &kept; }
}

module a = holds(ints);
int g() { return a::inner::go(ints::top()) + (a::shown::top() ? 1 : 0); }
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "stack : Stack";
      place "main.clm" "Item kept";
      place "main.clm" "kept; }";
      place "main.clm" "top(); }\n}\n\nint f";
      place "main.clm" "Item* item) { return item";
      place "main.clm" "stack::top() ?";
      place "main.clm" "top() ? 1 : 0; }\n\nmodule holds";
      place "main.clm" "Item*;";
      place "main.clm" "top();\n";
      place "main.clm" "inner::go";
      place "main.clm" "go(ints";
      place "main.clm" "shown::top";
      place "main.clm" "top() ? 1 : 0); }";
    ]
  in
  hover files places;
  declaration files places;
  definition files places;
  [%expect
    {|
    stack : Stack -> module stack
    Item kept -> type Item = struct {
        int value;
    };
    kept; } -> Item kept
    top(); }
    }

    int f -> Item* top()
    Item* item) { return item -> type Item;
    stack::top() ? -> module stack
    top() ? 1 : 0; }

    module holds -> Item* top()
    Item*; -> type Item;
    top();
     -> Item* top()
    inner::go -> module a::inner
    go(ints -> int go(int*)
    shown::top -> module a::shown
    top() ? 1 : 0); } -> Item* top()
    stack : Stack -> main.clm:6:8-6:13
    Item kept -> main.clm:7:10-7:14
    kept; } -> main.clm:9:10-9:14
    top(); }
    }

    int f -> main.clm:11:11-11:14
    Item* item) { return item -> main.clm:2:10-2:14
    stack::top() ? -> main.clm:6:8-6:13
    top() ? 1 : 0; }

    module holds -> main.clm:3:11-3:14
    Item*; -> main.clm:2:10-2:14
    top();
     -> main.clm:3:11-3:14
    inner::go -> main.clm:19:12-19:17
    go(ints -> main.clm:20:13-20:15
    shown::top -> main.clm:23:12-23:17
    top() ? 1 : 0); } -> main.clm:3:11-3:14
    stack : Stack -> main.clm:6:8-6:13
    Item kept -> main.clm:7:10-7:14
    kept; } -> main.clm:9:10-9:14
    top(); }
    }

    int f -> main.clm:11:11-11:14
    Item* item) { return item -> main.clm:7:10-7:14
    stack::top() ? -> main.clm:6:8-6:13
    top() ? 1 : 0; }

    module holds -> main.clm:11:11-11:14
    Item*; -> main.clm:2:10-2:14
    top();
     -> main.clm:3:11-3:14
    inner::go -> main.clm:19:12-19:17
    go(ints -> main.clm:20:13-20:15
    shown::top -> main.clm:23:12-23:17
    top() ? 1 : 0); } -> main.clm:28:15-28:18
    |}]

let%expect_test "in a module that the interface declares" =
  let interface =
    ( "lib.clmi",
      {|module counter : {
    type Step = struct { int by; };
    int add(Step step);
};
|}
    )
  in
  let code =
    ( "lib.clm",
      {|module counter {
    int count = 0;

    int add(Step step) {
        count += step.by;
        return count;
    }
}

int seen() { return counter::count + counter::add({ 1 }); }
|}
    )
  in
  let main =
    ( "main.clm",
      {|module lib = #include "lib";
int f(lib::counter::Step step) { return lib::counter::add(step); }
|}
    )
  in
  let places =
    [
      place "main.clm" "counter::Step";
      place "main.clm" "Step step";
      place "main.clm" "add(step)";
      place "lib.clm" "counter {";
      place "lib.clm" "Step step";
      place "lib.clm" "counter::add";
      place "lib.clm" "add({ 1 })";
    ]
  in
  let files = [ main; interface; code ] in
  hover files places;
  declaration files places;
  definition files places;
  [%expect
    {|
    counter::Step -> module counter
    Step step -> type Step = struct {
        int by;
    };
    add(step) -> int add(Step)
    counter { -> module counter
    Step step -> type Step = struct {
        int by;
    };
    counter::add -> module counter
    add({ 1 }) -> int add(Step)
    counter::Step -> lib.clmi:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    add(step) -> lib.clmi:3:9-3:12
    counter { -> lib.clm:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    counter::add -> lib.clm:1:8-1:15
    add({ 1 }) -> lib.clm:4:9-4:12
    counter::Step -> lib.clm:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    add(step) -> lib.clm:4:9-4:12
    counter { -> lib.clm:1:8-1:15
    Step step -> lib.clmi:2:10-2:14
    counter::add -> lib.clm:1:8-1:15
    add({ 1 }) -> lib.clm:4:9-4:12
    |}]

let%expect_test "a module that an interface declares, defined elsewhere" =
  let interface = "module type S {\n    int f();\n}\n\nmodule m : S;\n" in
  let files defined_as =
    [
      ( "main.clm",
        {|module a = #include "a";
int main() { return a::m::f(); }
|} );
      ("a.clmi", interface);
      ("b.clmi", interface);
      ("a.clm", "module b = #include \"b\";\nmodule m = b::m;\n");
      ("b.clm", "module a = #include \"a\";\n" ^ defined_as);
    ]
  in
  let places = [ place "main.clm" "m::f"; place "main.clm" "f();" ] in
  definition
    (files "\nmodule m {\n    int n = 0;\n\n    int f() { return n; }\n}\n")
    places;
  [%expect {|
    m::f -> b.clm:3:8-3:9
    f(); -> b.clm:6:9-6:10
    |}];
  (* Neither file defines it. *)
  definition (files "module m = a::m;\n") places;
  [%expect {|
    m::f -> a.clmi:5:8-5:9
    f(); -> b.clmi:2:9-2:10
    |}]

let%expect_test "a functor of a module type, and the code behind it" =
  let files =
    [
      ( "sigs.clm",
        {|module type Any { type Key; }

module type Boxes {
    module box(elem : Any) : { int size(elem::Key* key); };
}
|}
      );
      ( "main.clm",
        {|module sigs = #include "sigs";
module lib = #include "lib";
module ints = #include "ints";

module own : sigs::Boxes {
    module box(e : sigs::Any) {
        int size(e::Key* key) { return 1; }
    }
}

module again : sigs::Boxes = own;
module theirs : sigs::Boxes = lib::boxes;

module a = again::box(ints);
module b = theirs::box(ints);
module c = lib::boxes::box(ints);

module use(m : sigs::Boxes) {
    module d = m::box(ints);
}
|}
      );
      ( "lib.clmi",
        {|module sigs = #include "sigs";

module boxes : sigs::Boxes;
|} );
      ( "lib.clm",
        {|module boxes {
    module box(k : sigs::Any) {
        int size(k::Key* key) { return 2; }
    }
}
|}
      );
      ("ints.clm", {|type Key = int;
|});
    ]
  in
  let places =
    [
      place "main.clm" "box(ints);";
      place "main.clm" "box(ints);" ~nth:1;
      place "main.clm" "box(ints);" ~nth:2;
      place "main.clm" "box(ints);" ~nth:3;
    ]
  in
  declaration files places;
  [%expect
    {|
    box(ints); -> sigs.clm:4:12-4:15
    box(ints); -> sigs.clm:4:12-4:15
    box(ints); -> sigs.clm:4:12-4:15
    box(ints); -> sigs.clm:4:12-4:15
    |}];
  definition files places;
  [%expect
    {|
    box(ints); -> main.clm:6:12-6:15
    box(ints); -> lib.clm:2:12-2:15
    box(ints); -> lib.clm:2:12-2:15
    box(ints); -> sigs.clm:4:12-4:15
    |}]

let%expect_test "through several modules to the code" =
  let files =
    [
      ( "main.clm",
        {|module lib = #include "lib";

module type Counter {
    type Step;
    int next();
}

module one : Counter {
    type Step = int;

    int next() { return 1; }
}

module two : Counter = one;

module three : Counter = two;

module outer {
    module inner : Counter = three;
}

module mine = lib::maker(lib::far);

int main() {
    one::Step step = 0;
    return one::next()
        + two::next()
        + three::next()
        + outer::inner::next()
        + lib::counter::add(1)
        + lib::far::add(1)
        + lib::made::add(1)
        + mine::add(step);
}
|}
      );
      ( "lib.clmi",
        {|module type Adder { int add(int n); }

module counter : Adder;

module far : Adder;

module made : Adder;

module maker(elem : Adder) : Adder;
|}
      );
      ( "lib.clm",
        {|module impl = #include "impl";

module counter {
    int count = 0;

    int add(int n) {
        count += n;
        return count;
    }
}

module far = impl;

module maker(e : Adder) : Adder {
    int add(int n) { return e::add(n) + 1; }
}

module made = maker(counter);
|}
      );
      ( "impl.clm",
        {|int count = 0;

int add(int n) {
    count += n;
    return count;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "next()\n        + two";
      place "main.clm" "next()\n        + three";
      place "main.clm" "next()\n        + outer";
      place "main.clm" "next()\n        + lib";
      place "main.clm" "add(1)\n        + lib::far";
      place "main.clm" "add(1)\n        + lib::made";
      place "main.clm" "add(1)\n        + mine";
      place "main.clm" "add(step)";
    ]
  in
  declaration files places;
  [%expect
    {|
    next()
            + two -> main.clm:5:9-5:13
    next()
            + three -> main.clm:5:9-5:13
    next()
            + outer -> main.clm:5:9-5:13
    next()
            + lib -> main.clm:5:9-5:13
    add(1)
            + lib::far -> lib.clmi:1:25-1:28
    add(1)
            + lib::made -> lib.clmi:1:25-1:28
    add(1)
            + mine -> lib.clmi:1:25-1:28
    add(step) -> lib.clmi:1:25-1:28
    |}];
  definition files places;
  [%expect
    {|
    next()
            + two -> main.clm:11:9-11:13
    next()
            + three -> main.clm:11:9-11:13
    next()
            + outer -> main.clm:11:9-11:13
    next()
            + lib -> main.clm:11:9-11:13
    add(1)
            + lib::far -> lib.clm:6:9-6:12
    add(1)
            + lib::made -> impl.clm:3:5-3:8
    add(1)
            + mine -> lib.clm:15:9-15:12
    add(step) -> lib.clm:15:9-15:12
    |}];
  (* `a.clm` and `b.clm` define the module as each other. *)
  let files =
    [
      ( "circle.clm",
        {|module a = #include "a";

int main() { return a::m::get(); }
|} );
      ("a.clmi", {|module m : { int get(); };
|});
      ("a.clm", {|module b = #include "b";

module m = b::m;
|});
      ("b.clmi", {|module m : { int get(); };
|});
      ("b.clm", {|module a = #include "a";

module m = a::m;
|});
    ]
  in
  let places = [ place "circle.clm" "m::get"; place "circle.clm" "get" ] in
  declaration files places;
  [%expect {|
    m::get -> a.clmi:1:8-1:9
    get -> a.clmi:1:18-1:21
    |}];
  definition files places;
  [%expect {|
    m::get -> a.clmi:1:8-1:9
    get -> b.clmi:1:18-1:21
    |}]

let%expect_test "what a functor makes with a functor of its parameter" =
  let files =
    [
      ( "sigs.clm",
        {|module type Any { type Key; }

module type CellOf {
    type Cell;
    Cell*? none();
}

module type Maker {
    module make(elem : Any) : CellOf;
    int limit();
}
|}
      );
      ( "lib.clmi",
        {|module sigs = #include "sigs";

module tools : sigs::Maker;

module apply(m : sigs::Maker, elem : sigs::Any) : {
    module made : sigs::CellOf;
    module same : sigs::Maker;
};
|}
      );
      ( "lib.clm",
        {|module tools {
    module make(e : sigs::Any) {
        type Cell = struct { e::Key key; };
        Cell*? none() { return nullptr; }
    }

    int limit() { return 1; }
}

module apply(maker : sigs::Maker, e : sigs::Any) {
    module made = maker::make(e);
    module same = maker;
}
|}
      );
      ( "main.clm",
        {|module sigs = #include "sigs";
module lib = #include "lib";

module keys { type Key = int; }

module local : sigs::Maker {
    module make(e : sigs::Any) {
        type Cell = int;
        Cell*? none() { return nullptr; }
    }

    int limit() { return 2; }
}

module direct = lib::tools::make(keys);
module theirs = lib::apply(lib::tools, keys);
module ours = lib::apply(local, keys);

module twice(m : sigs::Maker) {
    module once = lib::apply(m, keys);
}

module deep = twice(local);
module again = lib::apply(theirs::same, keys);
module four = again::same::make(keys);

int main() {
    direct::Cell*? a = direct::none();
    theirs::made::Cell*? b = theirs::made::none();
    ours::made::Cell*? c = ours::made::none();
    deep::once::made::Cell*? d = deep::once::made::none();
    again::made::Cell*? e = again::made::none();
    four::Cell*? f = four::none();
    return again::same::limit() + ours::same::limit() + deep::once::same::limit();
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "Cell*? a";
      place "main.clm" "Cell*? b";
      place "main.clm" "Cell*? c";
      place "main.clm" "Cell*? d";
      place "main.clm" "Cell*? e";
      place "main.clm" "Cell*? f";
      place "main.clm" "none();";
      place "main.clm" "none();" ~nth:1;
      place "main.clm" "none();" ~nth:2;
      place "main.clm" "none();" ~nth:3;
      place "main.clm" "none();" ~nth:4;
      place "main.clm" "none();" ~nth:5;
      place "main.clm" "limit() + ours";
      place "main.clm" "limit() + deep";
      place "main.clm" "limit();";
      place "main.clm" "same::limit() + ours";
      place "main.clm" "same::limit() + deep";
      place "main.clm" "same::limit();";
      place "main.clm" "make(keys);";
      place "main.clm" "make(keys);" ~nth:1;
    ]
  in
  declaration files places;
  [%expect
    {|
    Cell*? a -> sigs.clm:4:10-4:14
    Cell*? b -> sigs.clm:4:10-4:14
    Cell*? c -> sigs.clm:4:10-4:14
    Cell*? d -> sigs.clm:4:10-4:14
    Cell*? e -> sigs.clm:4:10-4:14
    Cell*? f -> sigs.clm:4:10-4:14
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    none(); -> sigs.clm:5:12-5:16
    limit() + ours -> sigs.clm:10:9-10:14
    limit() + deep -> sigs.clm:10:9-10:14
    limit(); -> sigs.clm:10:9-10:14
    same::limit() + ours -> lib.clmi:7:12-7:16
    same::limit() + deep -> lib.clmi:7:12-7:16
    same::limit(); -> lib.clmi:7:12-7:16
    make(keys); -> sigs.clm:9:12-9:16
    make(keys); -> sigs.clm:9:12-9:16
    |}];
  definition files places;
  [%expect
    {|
    Cell*? a -> lib.clm:3:14-3:18
    Cell*? b -> lib.clm:3:14-3:18
    Cell*? c -> main.clm:8:14-8:18
    Cell*? d -> main.clm:8:14-8:18
    Cell*? e -> lib.clm:3:14-3:18
    Cell*? f -> lib.clm:3:14-3:18
    none(); -> lib.clm:4:16-4:20
    none(); -> lib.clm:4:16-4:20
    none(); -> main.clm:9:16-9:20
    none(); -> main.clm:9:16-9:20
    none(); -> lib.clm:4:16-4:20
    none(); -> lib.clm:4:16-4:20
    limit() + ours -> lib.clm:7:9-7:14
    limit() + deep -> main.clm:12:9-12:14
    limit(); -> main.clm:12:9-12:14
    same::limit() + ours -> lib.clm:1:8-1:13
    same::limit() + deep -> main.clm:6:8-6:13
    same::limit(); -> main.clm:6:8-6:13
    make(keys); -> lib.clm:2:12-2:16
    make(keys); -> lib.clm:2:12-2:16
    |}]

let%expect_test "functors that lead back to each other through a parameter" =
  let files =
    [
      ( "sigs.clm",
        {|module type Any { type Key; }

module type Sized { int size(); }

module type CellOf { module part : Sized; }

module type Maker { module make(elem : Any) : CellOf; }
|}
      );
      ( "lib.clmi",
        {|module sigs = #include "sigs";

module apply(m : sigs::Maker, e : sigs::Any) : sigs::CellOf;

module first : sigs::Maker;

module second : sigs::Maker;
|}
      );
      ( "lib.clm",
        {|module other = #include "other";

module apply(m : sigs::Maker, e : sigs::Any) {
    module made = m::make(e);
    module part = made::part;
}

module first {
    module make(e : sigs::Any) {
        module again = apply(other::same, e);
        module part = again::part;
    }
}

module second = other::same;
|}
      );
      ( "other.clmi",
        {|module sigs = #include "sigs";

module same : sigs::Maker;
|} );
      ("other.clm", {|module lib = #include "lib";
module same = lib::first;
|});
      ( "main.clm",
        {|module lib = #include "lib";

module keys { type Key = int; }

module start = lib::apply(lib::second, keys);

int main() {
    return start::part::size();
}
|}
      );
    ]
  in
  let places =
    [ place "main.clm" "part::size();"; place "main.clm" "size();" ]
  in
  definition files places;
  [%expect
    {|
    part::size(); -> sigs.clm:5:29-5:33
    size(); -> sigs.clm:3:25-3:29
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

let%expect_test "hover on what a C header declares" =
  let files =
    [
      ( "main.clm",
        {|module c = #include "<stdlib.h>";
int main() { return c::abs(c::EXIT_FAILURE); }
|}
      );
    ]
  in
  hover files [ place "main.clm" "abs"; place "main.clm" "EXIT_FAILURE" ];
  [%expect
    {|
    abs -> int abs(int)
    EXIT_FAILURE -> int EXIT_FAILURE = 1
    |}]

let headers =
  [
    ( "shape.h",
      {|#include "size.h"
#define LIMIT 10
#define TOTAL (count + 1)
#define COUNT count
#define DECLARE(name) int name(void)
struct point;
int area(struct point* p);
struct point { int x; };
enum { RED, GREEN };
extern int count;
DECLARE(made);
static int twice(int n);
static int twice(int n) { return 2 * n; }
|}
    );
    ("size.h", "typedef struct { int w; } Size;\n");
    ("other.h", "int other(void);\n");
  ]

let%expect_test "hover on a type whose body a C header does not give" =
  let saved =
    [
      ( "handle.h",
        {|typedef struct handle handle_t;
typedef union word word_t;
typedef struct { int fd; } known_t;
|}
      );
    ]
  in
  let files =
    [
      ( "main.clm",
        {|module h = #include "handle.h";

int is_open(h::handle_t* handle, h::word_t* word, h::known_t* known) {
    return known.fd;
}
|}
      );
    ]
  in
  hover ~saved files
    [
      place "main.clm" "handle_t";
      place "main.clm" "word_t";
      place "main.clm" "known_t";
    ];
  [%expect
    {|
    handle_t -> type handle_t = struct handle;
    word_t -> type word_t = union word;
    known_t -> type known_t = struct {
        int fd;
    };
    |}]

let%expect_test "definition in a C header" =
  let files =
    [
      ( "main.clm",
        {|module c = #include("shape.h", "other.h");
c::Size size;
int f(struct c::point* p) {
    return c::area(p) + c::LIMIT + c::TOTAL + c::COUNT + c::GREEN + c::made();
}
int main() { return c::twice(c::other()); }
|}
      );
      ( "user.clmi",
        {|module s = #include "shape.h";
int g(struct s::point* p);
|} );
    ]
  in
  let places =
    [
      place "main.clm" "c = ";
      place "main.clm" "c::area";
      place "main.clm" "Size";
      place "main.clm" "point";
      place "main.clm" "area";
      place "main.clm" "LIMIT";
      place "main.clm" "TOTAL";
      place "main.clm" "COUNT";
      place "main.clm" "GREEN";
      place "main.clm" "made";
      place "main.clm" "twice";
      place "main.clm" "other()";
      place "user.clmi" "s = ";
      place "user.clmi" "point";
    ]
  in
  declaration ~saved:headers files places;
  [%expect
    {|
    c =  -> shape.h:1:1-1:1, other.h:1:1-1:1
    c::area -> shape.h:1:1-1:1, other.h:1:1-1:1
    Size -> size.h:1:27-1:27
    point -> shape.h:6:8-6:8
    area -> shape.h:7:5-7:5
    LIMIT -> shape.h:2:9-2:9
    TOTAL -> shape.h:3:9-3:9
    COUNT -> shape.h:10:12-10:12
    GREEN -> shape.h:9:13-9:13
    made -> shape.h:11:1-11:1
    twice -> shape.h:12:12-12:12
    other() -> other.h:1:5-1:5
    s =  -> shape.h:1:1-1:1
    point -> shape.h:6:8-6:8
    |}];
  definition ~saved:headers files places;
  [%expect
    {|
    c =  -> shape.h:1:1-1:1, other.h:1:1-1:1
    c::area -> shape.h:1:1-1:1, other.h:1:1-1:1
    Size -> size.h:1:27-1:27
    point -> shape.h:8:8-8:8
    area -> shape.h:7:5-7:5
    LIMIT -> shape.h:2:9-2:9
    TOTAL -> shape.h:3:9-3:9
    COUNT -> shape.h:10:12-10:12
    GREEN -> shape.h:9:13-9:13
    made -> shape.h:11:1-11:1
    twice -> shape.h:13:12-13:12
    other() -> other.h:1:5-1:5
    s =  -> shape.h:1:1-1:1
    point -> shape.h:8:8-8:8
    |}]

let store =
  {|type Key;
type Entry = struct { int value; };
int limit;
int get(Key* key);
int missing();
extern int puts(const char* s);
|}

let store_code =
  {|type Key = struct { int id; };
int limit = 3;
int helper(int n);
int get(Key* key) { return helper(key->id); }
int helper(int n) { return n; }
|}

let user =
  {|module store = #include "store";
int f(store::Key* key, store::Entry e) {
    return store::get(key) + store::limit + store::missing();
}
|}

let in_store =
  [
    place "main.clm" "store = ";
    place "main.clm" "Key";
    place "main.clm" "Entry";
    place "main.clm" "get";
    place "main.clm" "limit";
    place "main.clm" "missing";
  ]

let%expect_test "another module, whose code is only on disk" =
  let saved = [ ("store.clm", store_code) ] in
  let files = [ ("store.clmi", store); ("main.clm", user) ] in
  let places =
    in_store @ [ place "store.clmi" "get"; place "store.clmi" "Key" ]
  in
  declaration ~saved files places;
  [%expect
    {|
    store =  -> store.clmi:1:1-1:1
    Key -> store.clmi:1:6-1:9
    Entry -> store.clmi:2:6-2:11
    get -> store.clmi:4:5-4:8
    limit -> store.clmi:3:5-3:10
    missing -> store.clmi:5:5-5:12
    get -> store.clmi:4:5-4:8
    Key -> store.clmi:1:6-1:9
    |}];
  definition ~saved files places;
  [%expect
    {|
    store =  -> store.clm:1:1-1:1
    Key -> store.clm:1:6-1:9
    Entry -> store.clmi:2:6-2:11
    get -> store.clm:4:5-4:8
    limit -> store.clm:2:5-2:10
    missing -> store.clmi:5:5-5:12
    get -> store.clm:4:5-4:8
    Key -> store.clm:1:6-1:9
    |}];
  implementation ~saved files places;
  [%expect
    {|
    store =  -> store.clm:1:1-1:1
    Key -> store.clm:1:6-1:9
    Entry -> store.clmi:2:6-2:11
    get -> store.clm:4:5-4:8
    limit -> store.clm:2:5-2:10
    missing -> store.clmi:5:5-5:12
    get -> store.clm:4:5-4:8
    Key -> store.clm:1:6-1:9
    |}]

let%expect_test "in the code of a module with an interface" =
  let files = [ ("store.clmi", store); ("store.clm", store_code) ] in
  let places =
    [
      place "store.clm" "Key* key";
      place "store.clm" "get";
      place "store.clm" "helper(key";
      place "store.clm" "key->id";
    ]
  in
  declaration files places;
  [%expect
    {|
    Key* key -> store.clmi:1:6-1:9
    get -> store.clmi:4:5-4:8
    helper(key -> store.clm:3:5-3:11
    key->id -> store.clm:4:14-4:17
    |}];
  definition files places;
  [%expect
    {|
    Key* key -> store.clm:1:6-1:9
    get -> store.clm:4:5-4:8
    helper(key -> store.clm:5:5-5:11
    key->id -> store.clm:4:14-4:17
    |}]

let%expect_test "another module with no code" =
  let files = [ ("store.clmi", store); ("main.clm", user) ] in
  definition files in_store;
  [%expect
    {|
    store =  -> store.clmi:1:1-1:1
    Key -> store.clmi:1:6-1:9
    Entry -> store.clmi:2:6-2:11
    get -> store.clmi:4:5-4:8
    limit -> store.clmi:3:5-3:10
    missing -> store.clmi:5:5-5:12
    |}]

let%expect_test "another module with no interface" =
  let files = [ ("store.clm", store_code); ("main.clm", user) ] in
  declaration files in_store;
  [%expect
    {|
    store =  -> store.clm:1:1-1:1
    Key -> store.clm:1:6-1:9
    Entry -> nothing
    get -> store.clm:4:5-4:8
    limit -> store.clm:2:5-2:10
    missing -> nothing
    |}];
  definition files in_store;
  [%expect
    {|
    store =  -> store.clm:1:1-1:1
    Key -> store.clm:1:6-1:9
    Entry -> nothing
    get -> store.clm:4:5-4:8
    limit -> store.clm:2:5-2:10
    missing -> nothing
    |}]

let%expect_test "a module in a parent directory" =
  let main =
    ( "app/main.clm",
      {|module shape = #include "../lib/shape";
int f() { return shape::one(); }
|}
    )
  in
  let interface = ("lib/shape.clmi", "int one();\n") in
  let code = ("lib/shape.clm", "int one() { return 1; }\n") in
  let places = [ place "app/main.clm" "one" ] in
  declaration ~saved:[ main; interface; code ] [ main ] places;
  definition ~saved:[ main; interface; code ] [ main ] places;
  [%expect
    {|
    one -> lib/shape.clmi:1:5-1:8
    one -> lib/shape.clm:1:5-1:8
    |}];
  declaration ~saved:[ main; code ] [ main; interface ] places;
  definition ~saved:[ main; interface ] [ main; code ] places;
  [%expect
    {|
    one -> lib/shape.clmi:1:5-1:8
    one -> lib/shape.clm:1:5-1:8
    |}]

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

let%expect_test "a second name for a parameter in the body of a functor" =
  let files =
    [
      ( "main.clm",
        {|module type Any {
    type Key;
    module type Boxes;
    module box : Boxes;
}

module type CellOf { int size(); }

module type Maker { module make(elem : Any) : CellOf; }

module keys {
    type Key = int;
    module type Boxes { int depth; }
    module box { int depth = 1; }
}

module tools : Maker {
    module make(e : Any) {
        int size() { return 1; }
    }
}

module apply(m : Maker, elem : Any) {
    module made = m::make(elem);
    module copy = elem;
    module maker = m;
}

module twice(m : Maker) {
    module once = apply(m, keys);
}

module a = apply(tools, keys);
module b = twice(tools);
module direct = tools::make(keys);
module again = a::maker::make(a::copy);

keys::Key key = 1;
a::copy::Key other = 2;

int main() {
    return a::made::size() + b::once::made::size() + direct::size() + again::size() - 4;
}
|}
      );
    ]
  in
  let places =
    [
      place "main.clm" "Key = int";
      place "main.clm" "Boxes {";
      place "main.clm" "make(keys)";
      place "main.clm" "make(a::copy)";
      place "main.clm" "copy);";
      place "main.clm" "Key key";
      place "main.clm" "Key other";
      place "main.clm" "copy::Key other";
      place "main.clm" "size() + b";
      place "main.clm" "size() + direct";
      place "main.clm" "size() + again";
      place "main.clm" "size() - 4";
    ]
  in
  declaration files places;
  [%expect
    {|
    Key = int -> main.clm:12:10-12:13
    Boxes { -> main.clm:13:17-13:22
    make(keys) -> main.clm:9:28-9:32
    make(a::copy) -> main.clm:9:28-9:32
    copy); -> main.clm:25:12-25:16
    Key key -> main.clm:12:10-12:13
    Key other -> main.clm:12:10-12:13
    copy::Key other -> main.clm:25:12-25:16
    size() + b -> main.clm:7:26-7:30
    size() + direct -> main.clm:7:26-7:30
    size() + again -> main.clm:7:26-7:30
    size() - 4 -> main.clm:7:26-7:30
    |}];
  definition files places;
  [%expect
    {|
    Key = int -> main.clm:12:10-12:13
    Boxes { -> main.clm:13:17-13:22
    make(keys) -> main.clm:18:12-18:16
    make(a::copy) -> main.clm:18:12-18:16
    copy); -> main.clm:11:8-11:12
    Key key -> main.clm:12:10-12:13
    Key other -> main.clm:12:10-12:13
    copy::Key other -> main.clm:11:8-11:12
    size() + b -> main.clm:19:13-19:17
    size() + direct -> main.clm:19:13-19:17
    size() + again -> main.clm:19:13-19:17
    size() - 4 -> main.clm:19:13-19:17
    |}]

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
