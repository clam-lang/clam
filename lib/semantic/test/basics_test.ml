open Fixture_queries

let%expect_test "hover, declaration, definition and highlight" =
  check
    [ Hover; Declaration; Definition; Highlight ]
    {|//- /shape.clmi
type Point = struct { int x; int y; };
| // decl:shape decl:path
//   ^^^^^ Point decl def
//                        ^ decl:x def:x
int sum(Point* p);
//  ^^^ decl:sum
//      ^^^^^ Point
//- /shape.clm
int sum(Point* p) { return p.x + p.y; }
| // def:shape def:path
//  ^^^ sum def
//      ^^^^^ Point
//- /main.clm
module shape = #include "shape";
//     ^^^^^ shape
//                       | path

type Id = int;
//   ^^ Id decl def
enum { RED, GREEN } colour = GREEN;
//     ^^^ RED decl def
//                  ^^^^^^ colour decl def

int twice(int n);
//  ^^^^^ twice decl

int twice(int n) { return n * 2; }
//  ^^^^^ twice def
//            ^ n decl def
//                 | return
//                        ^ n

int area(shape::Point* p, Id id) {
//       ^^^^^ shape
//              ^^^^^ Point
//                     ^ p decl def
//                        ^^ Id
    for (int i = 0; i < 2; i++) twice(i);
//           ^ i decl def
//                  ^ i
//                         ^ i
//                              ^^^^^ twice
//                                   | twice
//                                    ^ i
    auto copy = *p;
//       ^^^^ copy decl def
//               ^ p
    return shape::sum(p) + copy.x + id;
//         ^^^^^ shape
//                ^^^ sum
//                    ^ p
//                         ^^^^ copy
//                              ^ x
}

int main() { return (int)RED; }
//                       ^^^ RED
|};
  [%expect
    {|
    Point: type Point = struct {
        int x;
        int y;
    };
    sum: int sum(Point*)
    shape: module shape
    path: module shape
    Id: type Id = int;
    RED: enum { ... } RED = 0
    colour: enum { ... } colour
    twice: int twice(int)
    n: int n
    return: nothing
    p: Point* p
    i: int i
    copy: Point copy
    x: int x
    |}]

let%expect_test "highlight what is spelled alike but is another" =
  check [ Highlight ]
    {|module type Ord {
//          ^^^ Ord
    type Key;
    int compare(Key a, Key b);
}

module int_ord {
//     ^^^^^^^ int_ord
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
//     ^^^^ cell
//          ^^^^ elem
//                 ^^^ Ord
    int checks = 0;
//      ^^^^^^ checks

    bool same(elem::Key a, elem::Key b) {
//            ^^^^ elem
//                  ^^^ Key
//                         ^^^^ elem
//                               ^^^ Key
        checks++;
//      ^^^^^^ checks
        return elem::compare(a, b) == 0;
//             ^^^^ elem
    }
}

module a = cell(int_ord);
//     ^ a
//         ^^^^ cell
//              ^^^^^^^ int_ord
module b = cell(int_ord);
//         ^^^^ cell
//              ^^^^^^^ int_ord
module again = a;
//             ^ a

int first(int x) { return x; }
//            ^ x
//                        ^ x

int second(int x) { return x + a::checks + b::checks + again::checks; }
//             ^ x.2
//                         ^ x.2
//                             ^ a
//                                ^^^^^^ checks
//                                            ^^^^^^ checks
//                                                            ^^^^^^ checks
|};
  [%expect {| |}]

let%expect_test "highlight what has one definition" =
  check [ Highlight ]
    {|module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ compare
}

module int_ord {
    type Key = int;

    int compare(int a, int b) { return a - b; }
//      ^^^^^^^ compare.2
}

module cell(elem : Ord) {
    int cells(elem::Key a, elem::Key b) { return elem::compare(a, b); }
//                  ^^^ Key
//                               ^^^ Key
//                                                     ^^^^^^^ compare.3
}

module tree(item : Ord) {
    int trees(item::Key a, item::Key b) { return item::compare(a, b); }
//                                                     ^^^^^^^ compare.4
}

module s : Ord<Key = int> = int_ord;

int both(int a) { return s::compare(a, a) + int_ord::compare(a, a); }
//                          ^^^^^^^ compare.2
//                                                   ^^^^^^^ compare.2
|};
  [%expect {| |}]

let%expect_test "references" =
  check
    [ Declaration; Definition; References ]
    {|//- /main.clm
module shape = #include "shape";

type Id = int;
enum { RED, GREEN } colour = GREEN;

int twice(int n);

int twice(int n) { return n * 2; }

int area(shape::Point* p, Id id) {
//              ^^^^^ Point
    for (int i = 0; i < 2; i++) twice(i);
    auto copy = *p;
//       ^^^^ copy decl def
    return shape::sum(p) + copy.x + id;
//                ^^^ sum
//                         ^^^^ copy
}

int main() { return (int)RED; }
//- /shape.clmi closed
type Point = struct { int x; int y; };
//   ^^^^^ Point decl def
int sum(Point* p);
//  ^^^ sum decl
//      ^^^^^ Point
//- /shape.clm closed
int sum(Point* p) { return p.x + p.y; }
//  ^^^ sum def
//      ^^^^^ Point
//- /other.clm closed
module shape = #include "shape";

int perimeter(shape::Point* p) { return shape::sum(p) * 2; }
//                   ^^^^^ Point
//                                             ^^^ sum

int sum(int a) { return a; }
//- /_build/default/other.clm closed
module shape = #include "shape";
//             ^^^^^^^^^^^^^^^^ error: cannot find `shape.clmi` or `shape.clm`

int perimeter(shape::Point* p) { return shape::sum(p) * 2; }

int sum(int a) { return a; }
//- /notes/unrelated.clm closed
int count() { return 0; }
|};
  [%expect {| |}]

let%expect_test "a path through a `using`" =
  check [ Hover; Declaration ]
    {|//- /inner.clmi
int f();
| // decl:inner
//  ^ decl:f
//- /lib.clmi
module inner = #include "inner";
| // decl:lib
//- /main.clm
module lib = #include "lib";
using lib::inner;

int g() { return inner::f() + lib::inner::f(); }
//               ^^^^^ inner
//                      ^ f
//                            ^^^ lib
//                                 ^^^^^ inner
//                                        ^ f
|};
  [%expect {|
    inner: module inner
    f: int f()
    lib: module lib
    |}]

let%expect_test "the paths in constants and module types outside of functions" =
  (* `Interface` notes these names where it looks them up, as `Resolve` does in
     functions *)
  check
    [ Hover; Declaration; Definition; Highlight ]
    {|//- /sizes.clmi
constexpr int LIMIT = 8;
| // decl:sizes def:sizes
//            ^^^^^ LIMIT decl def
constexpr int HALF = LIMIT / 2;
//            ^^^^ HALF decl def
//                   ^^^^^ LIMIT
//- /main.clm
module sizes = #include "sizes";
//     ^^^^^ sizes

type Row = struct { int[sizes::HALF] xs; };
//                      ^^^^^ sizes
//                             ^^^^ HALF

module keyed(elem : { type Key; int hash(Key key); }) {
//                         ^^^ Key decl def
//                                       ^^^ Key
    int twice(elem::Key key) { return elem::hash(key) * 2; }
}
|};
  [%expect
    {|
    LIMIT: int LIMIT = 8
    HALF: int HALF = 4
    sizes: module sizes
    Key: type Key;
    |}]

let%expect_test "a path to a missing name, a tag of C, and a rejected function"
    =
  (* `shape` in `shape::missing` answers though `missing` does not. The path of
     a generic function is looked up by no phase, as the function is rejected,
     so its names answer nothing. *)
  check [ Hover ]
    {|//- /shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
//- /main.clm
module shape = #include "shape";
module c = #include "point.h";

int broken(shape::Point* p) {
    int a = shape::missing;
//          ^^^^^ shape
//                 ^^^^^^^ error: cannot find `missing` in module `shape`
//                  | missing
    return shape::sum(p);
}

struct c::point origin = {};
//     ^ c
//        ^^^^^ point

int first<T>(shape::Point* p) { return p.x; }
//        ^ error: generic functions are not implemented yet
//                   | generic
//- /point.h closed
struct point { int x; };
|};
  [%expect
    {|
    shape: module shape
    missing: nothing
    c: module <C>
    point: type struct point = struct {
        int x;
    };
    generic: nothing
    |}]

let%expect_test "the paths of modules and module types" =
  (* `Modules` notes these names where it looks them up: in a module
     expression, in a `using`, in a module type that is a path, and in a
     refinement, also in a functor that a `.clmi` declares. A path sees what is
     above it: the second `elem` of `module elem = elem;` is the parameter, and
     `inner` in `inner(third)` is the `inner` of `outer`, as the functor that it
     is written in cannot be applied in its own body. `compare` in
     `Ord<compare = int>` is an error, and still stands for the function. *)
  check
    [ Hover; Declaration; Definition ]
    {|//- /coll.clmi
module type Ord {
| // decl:coll
//          ^^^ decl:Ord def:Ord
    type Key;
//       ^^^ decl:Key def:Key
    int compare(Key a, Key b);
//      ^^^^^^^ decl:compare def:compare
}

module cell(elem : Ord) : { type Cell = struct { elem::Key key; }; };
//     ^^^^ decl:cell

module inner : { module deep : { int depth(); }; };

module sorted(elem : Ord) : Ord<Key = elem::Key>;
//                   ^^^ Ord
//                          ^^^ Ord
//                              ^^^ Key
//- /coll.clm
module cell(elem : Ord) : { type Cell = struct { elem::Key key; }; } {
| // def:coll
//     ^^^^ def:cell
}

module sorted(elem : Ord) : Ord<Key = elem::Key> {
    type Key = elem::Key;

    int compare(Key a, Key b) { return elem::compare(a, b); }
}

module inner {
    module deep {
        int depth() { return 1; }
    }
}
//- /main.clm
module coll = #include "coll";

module int_ord {
//     ^^^^^^^ decl:int_ord def:int_ord
    type Key = int;
    int compare(int a, int b) { return a - b; }
}

module b = coll::cell(int_ord);
//     ^ decl:b def:b
//         ^^^^ coll
//               ^^^^ cell
//                    ^^^^^^^ int_ord
module c = b;
//         ^ b

using module int_ord;
//           ^^^^^^^ int_ord
using coll::inner;
//    ^^^^ coll

module s : coll::Ord<Key = int> = int_ord;
//         ^^^^ coll
//               ^^^ Ord
//                   ^^^ Key
//                                ^^^^^^^ int_ord
module type Ints = coll::Ord<Key = long>;
//          ^^^^ decl:Ints def:Ints
//                 ^^^^ coll
//                       ^^^ Ord
//                           ^^^ Key
module type Again = Ints;
//                  ^^^^ Ints

module pair(e : coll::Ord, f : Ints) {
//              ^^^^ coll
//                    ^^^ Ord
//                             ^^^^ Ints
    int both(e::Key a, f::Key b) { return e::compare(a, a) + b; }
}

module type Wrong = coll::Ord<compare = int>;
//                            ^^^^^^^ compare
//                            ^^^^^^^ error: cannot find type `compare` in this module type

module keep(elem : coll::Ord) {
//          ^^^^ decl:elem def:elem
    module elem = elem;
//                ^^^^ elem
}

module outer(o : coll::Ord) {
    module inner(other : coll::Ord) {
//         ^^^^^ decl:outer_inner def:outer_inner
        int which() { return 1; }
    }

    module wrap(w : coll::Ord) {
        module inner(third : coll::Ord) {
            module made = inner(third);
//                        ^^^^^ outer_inner
        }
    }
}
|};
  [%expect
    {|
    Ord: module type Ord
    Key: type Key;
    coll: module coll
    cell: module cell(elem : Ord)
    int_ord: module int_ord
    b: module b
    Ints: module type Ints
    compare: int compare(Key, Key)
    elem: module elem
    outer_inner: module inner(other : coll::Ord)
    |}]

let%expect_test "the paths of a module declaration that is rejected" =
  (* A functor that is given too many arguments is rejected before they are
     looked up, so they answer nothing, and its own path answers. A module that
     is declared below is not seen, and answers nothing either. A module before
     a name that is not found answers. *)
  check [ Hover ]
    {|//- /main.clm
module type Any { type Key; }

module ints {
    type Key = int;
}

module f(e : Any) {
    type T = e::Key;
}

module twice = f(ints, ints);
//             ^ f
//             ^^^^^^^^^^^^^ error: functor `f` takes 1 argument but 2 arguments were supplied
//               ^^^^ nothing
module early = later::inner;
//             ^^^^^ error: `later` is used before it is defined
//             ^^^^^ nothing
module later {
    module inner = ints;
}
module bad = later::missing;
//           ^^^^^ later
//                  ^^^^^^^ error: cannot find module `missing` in module `later`
//                  ^^^^^^^ nothing
|};
  [%expect
    {|
    f: module f(e : Any)
    nothing: nothing
    later: module later
    |}]

let%expect_test "the declarations of modules and module types" =
  (* `Modules` notes the name of each module and module type where it
     declares it, and its place is there. An alias declares nothing new:
     `again` stands for `box`, whose declaration is above it, and `Measured`
     for `Sized`. The body in braces of `one` is declared by the name `one`,
     as is the instance of `Sized` that users see. The `square` that
     `shape.clmi` declares by its module type is defined in `shape.clm`. *)
  check
    [ Hover; Declaration; Definition ]
    {|//- /shape.clmi
module type Sized {
| // decl:shape
//          ^^^^^ Sized decl def
    int size();
}

module square : Sized;
//     ^^^^^^ square decl
//- /shape.clm
module square {
| // def:shape
//     ^^^^^^ square.2 decl def def:square
    int size() { return 4; }
}
//- /main.clm
module shape = #include "shape";
//     ^^^^^ shape
//             ^^^^^^^^ shape

module box {
//     ^^^ box decl def
    int side = 2;
}

module again = box;
//     ^^^^^ box
//             ^^^ box
module type Measured = shape::Sized;
//          ^^^^^^^^ Sized
//                            ^^^^^ Sized

module one : Measured {
//     ^^^ one decl def
//           ^^^^^^^^ Sized
    int size() { return again::side; }
//                      ^^^^^ box
}

int total() { return shape::square::size() + one::size(); }
//                          ^^^^^^ square
//                                           ^^^ one
|};
  [%expect
    {|
    Sized: module type Sized
    square: module square
    square.2: module square
    shape: module shape
    box: module box
    one: module one
    |}]

let%expect_test "the declaration of a module that no name of its own declares" =
  (* An alias in a module type, as `again`, is another name for `order`, so it
     goes to `order`, and so does `e::again`. The application in
     `module made : Counter = cell(ints);` is a module that no name declares:
     users see `made`, the instance of `Counter`, and that is where its
     definition is. *)
  check
    [ Hover; Declaration; Definition ]
    {|//- /main.clm
module type Any {
    type Key;
    int rank(Key key);
}

module type Holds {
    module order : Any;
//         ^^^^^ order decl def decl:again def:again decl:e_again def:e_again
    module again = order;
//         ^^^^^ again
//                 ^^^^^ order
}

module use(e : Holds) {
    int difference(e::order::Key key) { return e::again::rank(key) - e::order::rank(key); }
//                                                ^^^^^ e_again
}

module type Counter { int count(); }

module ints {
    type Key = int;
    int rank(int key) { return key; }
}

module cell(elem : Any) {
    int count() { return 1; }
}

module made : Counter = cell(ints);
//     ^^^^ made decl def

int main() { return made::count() - 1; }
//                  ^^^^ made
|};
  [%expect
    {|
    order: module order
    again: module again
    e_again: module e::again
    made: module made
    |}]

let%expect_test "an alias in a module type is its target through a parameter" =
  (* `again` is another name for `order` in `Holds`, so `e::again` is
     `e::order`, and the `rank` of each is one function *)
  check [ Highlight; References ]
    {|module type Any {
    type Key;
    int rank(Key key);
}

module type Holds {
    module order : Any;
    module again = order;
}

module cell(e : Holds) {
    int difference(e::order::Key key) { return e::again::rank(key) - e::order::rank(key); }
//                                                       ^^^^ rank
//                                                                             ^^^^ rank
}
|};
  [%expect {| |}]

let%expect_test "a module that is declared twice" =
  (* The second `box` is rejected, so its name declares nothing, and stands
     for nothing. *)
  check
    [ Hover; Declaration; Definition ]
    {|//- /main.clm
module box {
//     ^^^ box decl def
    int side = 2;
}

module box {
//     ^^^ error: the name `box` is declared multiple times
//     ^^^ nothing
    int side = 3;
}

module type Sized { int size(); }
//          ^^^^^ Sized decl def

module type Sized { int count(); }
//          ^^^^^ error: the name `Sized` is declared multiple times
//          ^^^^^ nothing
|};
  [%expect
    {|
    box: module box
    nothing: nothing
    Sized: module type Sized
    |}]

let%expect_test "an alias of a module" =
  check [ Hover; Declaration ]
    {|//- /inner.clmi
int f();
| // decl:again decl:inner
//  ^ decl:f
//- /lib.clmi
module inner = #include "inner";
| // decl:lib
//- /main.clm
module lib = #include "lib";
module again = lib::inner;
//     ^^^^^ again
//             ^^^ lib
//                  ^^^^^ inner

int g() { return again::f(); }
//               ^^^^^ again
//                      ^ f
|};
  [%expect
    {|
    again: module inner
    lib: module lib
    inner: module inner
    f: int f()
    |}]

let%expect_test "members" =
  check
    [ Hover; Definition; Highlight ]
    {|type Point = struct { int x; struct { int depth; }; };
//                        ^ x def
//                                        ^^^^^ depth def

type Size = struct { int x; int y; };
//                       ^ x.2 def

type Number = union { int whole; float part; };
//                        ^^^^^ whole def

type Token = enum union {
    long number;
//       ^^^^^^ number def
    void end;
};

module type Any { type Key; }

module boxes(elem : Any) {
    type Box = struct { elem::Key* key; int count; };
//                                          ^^^^^ count def

    int count_of(Box* box) { return box.count; }
//                                      ^^^^^ count
}

module ints {
    type Key = int;
}

module a = boxes(ints);
module b = boxes(ints);

int sum(Point p, Size s, Number n, a::Box* first, b::Box* second) {
    Point copy = { .x = 1, .depth = 2 };
//                  ^ x
//                          ^^^^^ depth
    return p.x + copy.x + s.x + p.depth + n.whole + first.count + second.count;
//           ^ x
//                    ^ x
//                          ^ x.2
//                                ^^^^^ depth
//                                          ^^^^^ whole
//                                                        ^^^^^ count
//                                                                       ^^^^^ count
}

long value(Token token) {
    Token other = { .number = 5 };
//                   ^^^^^^ number
    switch (token) {
        case .number(n): return n;
//            ^^^^^^ number
        case .end: return value(other);
    }
}
|};
  [%expect
    {|
    x: int x
    depth: int depth
    x.2: int x
    whole: int whole
    number: long number
    count: int count
    |}]

let%expect_test "a member of a body in a module type" =
  check
    [ Hover; Definition; Highlight ]
    {|module type Pairs { type Pair = struct { int first; }; }

module q {
    type Pair = struct { int first; };
//                           ^^^^^ first.3 def
}

module p : Pairs = q;
module r : Pairs = q;

int sum(p::Pair one, r::Pair two, q::Pair three) {
    return one.first + two.first + three.first;
//             ^^^^^ first
//                         ^^^^^ first.2
//                                       ^^^^^ first.3
}
|};
  [%expect
    {|
    first.3: int first
    first: int first
    first.2: int first
    |}]

let%expect_test "in a file with errors" =
  check [ Hover; Definition ]
    {|int f(int n) {
//        ^ def:n
    int m = n;
//      ^ def:m
//          ^ n
    return m +;
//         ^ m
//            ^ error: expected an expression, found `;`
//              | error: expected `}`, found the end of the file
|};
  [%expect {|
    n: int n
    m: int m
    |}]

let%expect_test "in a constexpr function that a type needs" =
  (* `area` is checked while the types of the file are read, and not with the
     other functions. *)
  check
    [ Hover; Definition; Highlight ]
    {|int[area(2)] cells = {};

constexpr int area(int n) {
//                     ^ n def
    Pair pair = { n, .b = 3 };
//  ^^^^ Pair
//       ^^^^ pair def
//                ^ n
//                    ^ b
    type Inner = struct { Pair whole; };
//       ^^^^^ Inner def
//                        ^^^^ Pair
//                             ^^^^^ whole def
    Inner inner = { pair };
//  ^^^^^ Inner
//        ^^^^^ inner def
//                  ^^^^ pair
    return inner.whole.a * pair.b;
//         ^^^^^ inner
//               ^^^^^ whole
//                     ^ a
//                         ^^^^ pair
//                              ^ b
}

type Pair = struct { int a; int b; };
//   ^^^^ Pair def
//                       ^ a def
//                              ^ b def
|};
  [%expect
    {|
    n: int n
    Pair: type Pair = struct {
        int a;
        int b;
    };
    pair: Pair pair
    b: int b
    Inner: nothing
    whole: Pair whole
    inner: Inner inner
    a: int a
    |}]

let%expect_test
    "in a constexpr function that a struct needs to know its members" =
  check
    [ Hover; Definition; Highlight ]
    {|type Buf = struct { int[size()] cells; int used; };
//   ^^^ Buf def
//                      ^^^^ size
//                              ^^^^^ cells def
//                                         ^^^^ used def

constexpr int size() {
//            ^^^^ size def
    Buf b = {};
//  ^^^ Buf
//  ^^^ error: cycle detected when computing the members of `Buf`
//      ^ b def
    Buf*? far = nullptr;
//  ^^^ Buf
//        ^^^ far def
    int n = 1;
//      ^ n def
    return n;
//         ^ n
}

int count(Buf* buf) { return buf.used; }
//        ^^^ Buf
//             ^^^ buf def
//                           ^^^ buf
//                               ^^^^ used
|};
  [%expect
    {|
    Buf: type Buf = struct {
        _ cells;
        int used;
    };
    size: constexpr int size()
    cells: _ cells
    used: int used
    b: _ b
    far: Buf*? far
    n: int n
    buf: Buf* buf
    |}]

let%expect_test "the attributes of a function that a caller is concerned by" =
  check [ Hover; Definition ]
    {|//- /main.clm
[[noreturn]] void stop(int code);
void stop(int code) {
//   ^^^^ stop def
    loop {
    }
}
[[nodiscard("text"), maybe_unused]] int next() {
//                                      ^^^^ next def
    return 1;
}
int main() {
    stop(1);
//  ^^^^ stop
}
|};
  [%expect
    {|
    stop: [[noreturn]] void stop(int)
    next: [[nodiscard]] int next()
    |}]

let%expect_test "the constexpr constants of functions" =
  check
    [ Hover; Declaration; Definition; Highlight ]
    {|//- /table.clmi
constexpr int half(int n) {
    constexpr int TWO = 2;
//                ^^^ TWO decl def
    return n / TWO;
//             ^^^ TWO
}
//- /table.clm
//- /main.clm
int f(int n) {
    constexpr int N = 4;
//                ^ N decl def
    constexpr unsigned char M = N * 2;
//                          ^ M decl def
//                              ^ N
    constexpr auto INFERRED = 1.5;
//                 ^^^^^^^^ INFERRED decl def
    enum { ENUMERATOR = M + 1 } e = ENUMERATOR;
//         ^^^^^^^^^^ ENUMERATOR decl def
//                      ^ M
//                                  ^^^^^^^^^^ ENUMERATOR
    type Row = struct { int[N] cells; };
//                          ^ N
    {
        constexpr int N = 5;
//                    ^ inner decl def
        n += N;
//           ^ inner
    }
    if (constexpr int HEADER = 3; n > HEADER) {
//                    ^^^^^^ HEADER decl def
//                                    ^^^^^^ HEADER
        n += N;
//           ^ N
    }
    return n;
}
|};
  [%expect
    {|
    TWO: int TWO = 2
    N: int N = 4
    M: unsigned char M = 8
    INFERRED: double INFERRED
    ENUMERATOR: enum { ... } ENUMERATOR = 9
    inner: int N = 5
    HEADER: int HEADER = 3
    |}]

let%expect_test "the constexpr constants of functions that have an error" =
  check
    [ Hover; Declaration; Definition; Highlight ]
    {|//- /main.clm
int f(int n) {
//        ^ n decl def
    constexpr int OF_PARAMETER = n;
//                ^^^^^^^^^^^^ OF_PARAMETER decl def
//                               ^ n
//                               ^ error: attempt to use a non-constant value in a constant
    constexpr int NEEDS_ITSELF = NEEDS_ITSELF + 1;
//                ^^^^^^^^^^^^ NEEDS_ITSELF decl def
//                ^^^^^^^^^^^^ error: cycle detected when evaluating `NEEDS_ITSELF`
//                               ^^^^^^^^^^^^ NEEDS_ITSELF
    constexpr int AFTER = OF_PARAMETER + 1;
//                ^^^^^ AFTER decl def
//                        ^^^^^^^^^^^^ OF_PARAMETER
    int[AFTER] xs = {};
//      ^^^^^ AFTER
    return AFTER;
//         ^^^^^ AFTER
}
|};
  [%expect
    {|
    n: int n
    OF_PARAMETER: nothing
    NEEDS_ITSELF: nothing
    AFTER: nothing
    |}]

let%expect_test "a call of a constexpr function of another file" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /low.clm
constexpr int half(int n) { return n / 2; }
//            ^^^^ half decl def
//- /table.clm
module low = #include "low";
type Size = struct { int rows; int columns; };
//   ^^^^ Size decl def
constexpr int cells(Size s) { return low::half(s.rows * s.columns); }
//            ^^^^^ cells decl def
//                                        ^^^^ half
//- /main.clm
module table = #include "table";
int[table::cells({ 2, 3 })] numbers = {};
//         ^^^^^ cells
//                          ^^^^^^^ numbers decl def
type Row = struct { int[table::cells({ 4, 2 })] cells; };
//                             ^^^^^ cells
constexpr int COUNT = table::cells({ 2, 2 });
//                           ^^^^^ cells
constexpr int own(table::Size s) { return table::cells(s); }
//                       ^^^^ Size
//                                               ^^^^^ cells
int[own({ 1, 2 })] one = {};
|};
  [%expect
    {|
    half: constexpr int half(int)
    Size: type Size = struct {
        int rows;
        int columns;
    };
    cells: constexpr int cells(Size)
    numbers: int[3] numbers
    |}]

let%expect_test "a constexpr function that an interface defines" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /low.clmi
constexpr int half(int n) { return n / 2; }
//            ^^^^ half decl def
//                     ^ n decl def
//                                 ^ n
//- /low.clm
//- /table.clmi
module low = #include "low";
type Key;
//   ^^^ Key decl
type Size = struct { int rows; int columns; };
//   ^^^^ Size decl def
//                       ^^^^ rows decl def
constexpr int cells(Size s, Key*? key) {
//            ^^^^^ cells decl def
//                  ^^^^ Size
//                       ^ s decl def
//                          ^^^ Key
//                                ^^^ key decl def
    type Held = struct { Key*? key; int count; };
//       ^^^^ Held decl def
//                                      ^^^^^ count decl def
    Held held = { key, low::half(s.rows) };
//  ^^^^ Held
//       ^^^^ held decl def
//                ^^^ key
//                          ^^^^ half
//                               ^ s
//                                 ^^^^ rows
    return held.count;
//         ^^^^ held
//              ^^^^^ count
}
//- /table.clm
type Key = int;
//   ^^^ Key def
int own() { return cells({ 1, 2 }, nullptr); }
//                 ^^^^^ cells
//- /main.clm
module table = #include "table";
int[table::cells({ 2, 3 }, nullptr)] numbers = {};
//         ^^^^^ cells
|};
  [%expect
    {|
    half: constexpr int half(int)
    n: int n
    Key, which differs:
    //- /table.clmi
    type Key;
    //   ^^^ type Key;
    constexpr int cells(Size s, Key*? key) {
    //                          ^^^ type Key;
    //- /table.clm
    type Key = int;
    //   ^^^ type Key = int;
    Size: type Size = struct {
        int rows;
        int columns;
    };
    rows: int rows
    cells, which differs:
    //- /table.clmi
    constexpr int cells(Size s, Key*? key) {
    //            ^^^^^ constexpr int cells(Size, Key*?)
    //- /table.clm
    int own() { return cells({ 1, 2 }, nullptr); }
    //                 ^^^^^ constexpr int cells(Size, int*?)
    //- /main.clm
    int[table::cells({ 2, 3 }, nullptr)] numbers = {};
    //         ^^^^^ constexpr int cells(Size, Key*?)
    s: Size s
    key: Key*? key
    Held: nothing
    count: int count
    held: Held held
    |}]

let%expect_test "a call of a constexpr function of a file with an error" =
  check [ Hover; Definition ]
    {|//- /table.clm
constexpr int wrong() { return missing; }
//            ^^^^^ wrong def
//                             ^^^^^^^ error: cannot find `missing` in this scope
constexpr int right(int n) { return 8 / n; }
//            ^^^^^ right def
//- /main.clm
module table = #include "table";
int[table::wrong()] first = {};
//         ^^^^^ wrong
//                  ^^^^^ first def
int[table::right(0)] second = {};
//         ^^^^^ right
|};
  [%expect
    {|
    wrong: constexpr int wrong()
    right: constexpr int right(int)
    first: _ first
    |}]

let%expect_test "the example of lib/test_fixture/name_checks.mli" =
  check
    [ Declaration; Definition ]
    {|//- /shape.clmi
type Point = struct { int x; int y; };
//   ^^^^^ Point decl def
int sum(Point* p);
//  ^^^ sum decl
//- /shape.clm
int sum(Point* p) { return p.x + p.y; }
//  ^^^ sum def
//- /main.clm
module shape = #include "shape";
int area(shape::Point* p) { return shape::sum(p); }
//              ^^^^^ Point
//                                        ^^^ sum
|}

let%expect_test "the example of docs/internals/semantic.md" =
  check
    [ Hover; Declaration; Definition ]
    {|//- /shape.clmi
int sum(int a, int b);
//  ^^^ sum decl
//- /shape.clm
int sum(int a, int b) { return a + b; }
//  ^^^ sum def
//- /main.clm
module shape = #include "shape";
int twice(int a) { return shape::sum(a, a); }
//                               ^^^ sum
|};
  [%expect {| sum: int sum(int, int) |}]
