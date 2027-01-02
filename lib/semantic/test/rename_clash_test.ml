(* [Rename.at] with a new name that is there already: what it refuses, and where
   the same name is fine. *)

open Fixture_queries

let%expect_test "a use that a parameter captures" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int total = 1;
//  ^^^^^ refused: cannot rename `total` to `count`: `total` at `main.clm:4:12` would stand for what `main.clm:3:13` declares

int add(int count) {
    return total + count;
}
|};
  [%expect {| |}]

let%expect_test "a use that a local captures, of another type" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int total = 1;
//  ^^^^^ refused: cannot rename `total` to `count`: `total` at `main.clm:5:12` would stand for what `main.clm:4:10` declares

int first(int* keys) {
    int* count = keys;
    return total + *count;
}
|};
  [%expect {| |}]

let%expect_test "a parameter that hides a global" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int count = 1;

int add(int n) {
//          ^ refused: cannot rename `n` to `count`: `count` at `main.clm:4:16` would no longer stand for what `main.clm:1:5` declares
    return n + count;
}
|};
  [%expect {| |}]

let%expect_test "a local that hides a parameter below it" =
  check_rename ~new_name:"n"
    {|//- /main.clm
int add(int n) {
    int before = n;
    {
        int other = before;
//          ^^^^^ refused: cannot rename `other` to `n`: `n` at `main.clm:5:26` would no longer stand for what `main.clm:1:13` declares
        before = other + n;
    }
    return before;
}
|};
  [%expect {| |}]

let%expect_test "a local in an inner block that hides nothing that is used" =
  check_rename ~new_name:"n"
    {|//- /main.clm
int add(int n) {
    int before = n;
    {
        int other = before;
//          ^^^^^ other
        before = other + 1;
//               ^^^^^ other
    }
    return before + n;
}
|};
  [%expect {| |}]

let%expect_test "two globals" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int count = 1;
int total = 2;
//  ^^^^^ refused: cannot rename `total` to `count`: it would be an error at `main.clm:2:5`: the name `count` is declared multiple times (`main.clm:1:5`: previous declaration of `count` here)

int sum() { return count + total; }
|};
  [%expect {| |}]

let%expect_test "a global above the one that has the name" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int total = 2;
//  ^^^^^ refused: cannot rename `total` to `count`: it would be an error at `main.clm:2:5`: the name `count` is declared multiple times (`main.clm:1:5`: previous declaration of `count` here)
int count = 1;
|};
  [%expect {| |}]

let%expect_test "a function and its prototypes" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int total(int a);
//  ^^^^^ refused: cannot rename `total` to `count`: it would be an error at `main.clm:5:5`: the name `count` is declared multiple times (`main.clm:2:5`: previous declaration of `count` here)
int count(int a) { return a; }

int twice(int a) { return total(a) * count(a); }
int total(int a) { return a + 1; }
|};
  [%expect {| |}]

let%expect_test "a type and a global" =
  check_rename ~new_name:"Count"
    {|//- /main.clm
type Total = int;
//   ^^^^^ refused: cannot rename `Total` to `Count`: it would be an error at `main.clm:2:5`: the name `Count` is declared multiple times (`main.clm:1:6`: previous declaration of `Count` here)
int Count = 1;
|};
  [%expect {| |}]

let%expect_test "the members of a module" =
  check_rename ~new_name:"count"
    {|//- /main.clm
module m {
    int count = 1;
    int total = 2;
//      ^^^^^ refused: cannot rename `total` to `count`: it would be an error at `main.clm:3:9`: the name `count` is declared multiple times (`main.clm:2:9`: previous declaration of `count` here)
}
|};
  [%expect {| |}]

let%expect_test "the members of a module type" =
  check_rename ~new_name:"Value"
    {|//- /main.clm
module type Ord {
    type Key;
//       ^^^ refused: cannot rename `Key` to `Value`: it would be an error at `main.clm:3:10`: the name `Value` is declared multiple times (`main.clm:2:10`: previous declaration of `Value` here)
    type Value;
}
|};
  [%expect {| |}]

let%expect_test "two parameters" =
  check_rename ~new_name:"b"
    {|//- /main.clm
int sub(int a, int b) { return a - b; }
//          ^ refused: cannot rename `a` to `b`: it would be an error at `main.clm:1:20`: the name `b` is declared multiple times (`main.clm:1:13`: previous declaration of `b` here)
|};
  [%expect {| |}]

let%expect_test "a parameter and a local of the body" =
  check_rename ~new_name:"b"
    {|//- /main.clm
int twice(int a) {
//            ^ refused: cannot rename `a` to `b`: it would be an error at `main.clm:2:9`: the name `b` is declared multiple times (`main.clm:1:15`: previous declaration of `b` here)
    int b = 2;
    return a * b;
}
|};
  [%expect {| |}]

let%expect_test "two fields" =
  check_rename ~new_name:"y"
    {|//- /main.clm
type Point = struct { int x; int y; };
//                        ^ refused: cannot rename `x` to `y`: it would be an error at `main.clm:1:34`: the member `y` is declared multiple times (`main.clm:1:27`: previous declaration of `y` here)
|};
  [%expect {| |}]

let%expect_test "a field of an anonymous struct" =
  check_rename ~new_name:"y"
    {|//- /main.clm
type Point = struct { struct { int x; }; int y; };
//                                 ^ refused: cannot rename `x` to `y`: it would be an error at `main.clm:1:46`: the member `y` is declared multiple times (`main.clm:1:36`: previous declaration of `y` here)
|};
  [%expect {| |}]

let%expect_test "a field with the name of a global" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int count = 1;
type Box = struct { int size; };
//                      ^^^^ size

int sum(Box b) { return b.size + count; }
//                        ^^^^ size
|};
  [%expect {| |}]

let%expect_test "an enumerator and a global" =
  check_rename ~new_name:"Count"
    {|//- /main.clm
type Kind = enum { Red, Green };
//                 ^^^ refused: cannot rename `Red` to `Count`: it would be an error at `main.clm:2:5`: the name `Count` is declared multiple times (`main.clm:1:20`: previous declaration of `Count` here)
int Count = 1;
|};
  [%expect {| |}]

let%expect_test "two cases of an enum union" =
  check_rename ~new_name:"number"
    {|//- /main.clm
type Value = enum union { int whole; double number; };
//                            ^^^^^ refused: cannot rename `whole` to `number`: it would be an error at `main.clm:1:45`: the member `number` is declared multiple times (`main.clm:1:31`: previous declaration of `number` here)
|};
  [%expect {| |}]

let%expect_test "two struct types" =
  check_rename ~new_name:"Size"
    {|//- /main.clm
type Point = struct { int x; };
//   ^^^^^ refused: cannot rename `Point` to `Size`: it would be an error at `main.clm:2:6`: the name `Size` is declared multiple times (`main.clm:1:6`: previous declaration of `Size` here)
type Size = struct { int w; };
|};
  [%expect {| |}]

let%expect_test "two modules" =
  check_rename ~new_name:"b"
    {|//- /main.clm
module a { int x = 1; }
//     ^ refused: cannot rename `a` to `b`: it would be an error at `main.clm:2:8`: the name `b` is declared multiple times (`main.clm:1:8`: previous declaration of `b` here)
module b { int x = 1; }
|};
  [%expect {| |}]

let%expect_test "a module and a functor" =
  check_rename ~new_name:"cell"
    {|//- /main.clm
module type Any { type Key; }
module a { type Key = int; }
//     ^ refused: cannot rename `a` to `cell`: it would be an error at `main.clm:3:8`: the name `cell` is declared multiple times (`main.clm:2:8`: previous declaration of `cell` here)
module cell(elem : Any) { int x = 1; }
|};
  [%expect {| |}]

let%expect_test "a module and an alias of it" =
  check_rename ~new_name:"t"
    {|//- /main.clm
module s { int x = 1; }
//     ^ refused: cannot rename `s` to `t`: it would be an error at `main.clm:2:8`: the name `t` is declared multiple times (`main.clm:1:8`: previous declaration of `t` here)
module t = s;
|};
  [%expect {| |}]

let%expect_test "two module types" =
  check_rename ~new_name:"Ord"
    {|//- /main.clm
module type Any { type Key; }
//          ^^^ refused: cannot rename `Any` to `Ord`: it would be an error at `main.clm:2:13`: the name `Ord` is declared multiple times (`main.clm:1:13`: previous declaration of `Ord` here)
module type Ord { type Key; }
|};
  [%expect {| |}]

let%expect_test "a module, a module type and a variable of one name" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int count = 1;
module inner { int depth = 1; }
//     ^^^^^ inner
module type Inner { int depth; }
//          ^^^^^ Inner

int sum() { return count + inner::depth; }
//                         ^^^^^ inner
|};
  [%expect {| |}]

let%expect_test "two parameters of a functor, and a module that one hides" =
  check_rename ~new_name:"elem"
    {|//- /main.clm
module type Any { type Key; }
module ints { type Key = int; }
//     ^^^^ refused: cannot rename `ints` to `elem`: `ints` at `main.clm:5:53` would stand for what `main.clm:4:13` declares

module cell(elem : Any, other : Any) {
//                      ^^^^^ refused: cannot rename `other` to `elem`: it would be an error at `main.clm:4:25`: the name `elem` is declared multiple times (`main.clm:4:13`: previous declaration of `elem` here)
    type Pair = struct { elem::Key a; other::Key b; ints::Key c; };
}
|};
  [%expect {| |}]

let%expect_test "the module of a body that hides one around it" =
  check_rename ~new_name:"b"
    {|//- /main.clm
int b = 3;
module m {
    int a = 1;
//      ^ refused: cannot rename `a` to `b`: `b` at `main.clm:4:26` would no longer stand for what `main.clm:1:5` declares
    int twice() { return b * 2; }
}
|};
  [%expect {| |}]

let%expect_test "a local that hides a module-level type" =
  check_rename ~new_name:"Point"
    {|//- /main.clm
type Point = struct { int x; };

int f() {
    int p = 1;
//      ^ refused: cannot rename `p` to `Point`: `Point` at `main.clm:5:5` would no longer stand for what `main.clm:1:6` declares
    Point q = { 1 };
    return p + q.x;
}
|};
  [%expect {| |}]

let%expect_test "using module, hidden by a declaration of the file" =
  check_rename ~new_name:"count"
    {|//- /lib.clm
int total = 1;
//  ^^^^^ refused: cannot rename `total` to `count`: `total` at `main.clm:6:28` would stand for what `main.clm:4:5` declares
//- /main.clm
module lib = #include "lib";
using module lib;

int count = 2;

int sum() { return count + total; }
|};
  [%expect {| |}]

let%expect_test "using module, hidden by a declaration, with no use" =
  check_rename ~new_name:"count"
    {|//- /lib.clm
int total = 1;
//  ^^^^^ total
//- /main.clm
module lib = #include "lib";
using module lib;

int count = 2;

int sum() { return count + lib::total; }
//                              ^^^^^ total
|};
  [%expect {| |}]

let%expect_test
    "a file without the old name, where a using makes the new one ambiguous" =
  check_rename ~new_name:"count"
    {|//- /one.clm
int total = 1;
//  ^^^^^ refused: cannot rename `total` to `count`: it would be an error at `main.clm:6:22`: `count` is ambiguous
//- /two.clm
int count = 2;
//- /main.clm
module one = #include "one";
module two = #include "two";
using module one;
using module two;

int twice() { return count * 2; }
|};
  [%expect {| |}]

let%expect_test
    "a file without the old name, where a using captures the new one" =
  check_rename ~new_name:"count"
    {|//- /one.clm
int total = 1;
//  ^^^^^ refused: cannot rename `total` to `count`: `count` at `main.clm:8:26` would no longer stand for what `main.clm:3:5` declares
//- /main.clm
module one = #include "one";

int count = 2;

module inner {
    using module one;

    int twice() { return count * 2; }
}
|};
  [%expect {| |}]

let%expect_test "a using of one name" =
  check_rename ~new_name:"count"
    {|//- /one.clm
int total = 1;
//  ^^^^^ refused: cannot rename `total` to `count`: it would be an error at `main.clm:2:12`: the name `count` is declared multiple times (`main.clm:4:5`: previous declaration of `count` here)
//- /main.clm
module one = #include "one";
using one::total;

int count = 2;
|};
  [%expect {| |}]

let%expect_test "a using that would bring in a module too" =
  check_rename ~new_name:"inner"
    {|//- /one.clm
int total = 1;
//  ^^^^^ refused: cannot rename `total` to `inner`: `total` at `main.clm:2:12` would stand for what `one.clm:2:8` declares
module inner { int depth = 1; }
//- /main.clm
module one = #include "one";
using one::total;

int twice() { return total * 2; }
|};
  [%expect {| |}]

let%expect_test "a clash in a module that is matched" =
  check_rename ~new_name:"order"
    {|//- /ord.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ refused: cannot rename `compare` to `order`: it would be an error at `main.clm:7:9`: the name `order` is declared multiple times (`main.clm:5:9`: previous declaration of `order` here)
}
//- /main.clm
module ord = #include "ord";

module ints {
    type Key = int;
    int order = 1;

    int compare(int a, int b) { return a - b; }
}

module s : ord::Ord<Key = int> = ints;
|};
  [%expect {| |}]

let%expect_test "a capture in a module that is matched" =
  check_rename ~new_name:"order"
    {|//- /ord.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
//      ^^^^^^^ refused: cannot rename `compare` to `order`: `compare` at `main.clm:8:46` would stand for what `main.clm:8:30` declares
}
//- /main.clm
module ord = #include "ord";

module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; }

    int twice(int(int, int)* order) { return compare(1, 2) + order(1, 2); }
}

module s : ord::Ord<Key = int> = ints;
|};
  [%expect {| |}]

let%expect_test "an interface and its code" =
  check_rename ~new_name:"count"
    {|//- /lib.clmi
int total(int a);
//  ^^^^^ refused: cannot rename `total` to `count`: it would be an error at `lib.clm:1:5`: `count` is declared as a function in the module's interface
//- /lib.clm
int count = 1;
int total(int a) { return a + count; }
//- /main.clm
module lib = #include "lib";

int one() { return lib::total(1); }
|};
  [%expect {| |}]

let%expect_test "a private name and one of the interface" =
  check_rename ~new_name:"Count"
    {|//- /lib.clmi
type Count = int;
//- /lib.clm
type Total = int;
//   ^^^^^ refused: cannot rename `Total` to `Count`: it would be an error at `lib.clm:1:6`: `Count` is already defined by the module's interface
Count one() { Total t = 1; return t; }
|};
  [%expect {| |}]

let%expect_test "unrelated scopes and sibling blocks" =
  check_rename ~new_name:"count"
    {|//- /main.clm
module other { int count = 1; }

int total = 1;
//  ^^^^^ total

int one(int count) { return count; }

int two(int n) { return n + total; }
//          ^ n
//                      ^ n
//                          ^^^^^ total
|};
  [%expect {| |}]

let%expect_test "a sibling block" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int two(int n) {
    { int count = 1; n += count; }
    { int other = 2; n += other; }
//        ^^^^^ other
//                        ^^^^^ other
    return n;
}
|};
  [%expect {| |}]

let%expect_test "the same name" =
  check_rename ~new_name:"total"
    {|//- /main.clm
int total = 1;
//  ^^^^^ total

int twice() { return total * 2; }
//                   ^^^^^ total
|};
  [%expect {| |}]

let%expect_test "a type of the prelude" =
  check_rename ~new_name:"size_t"
    {|//- /main.clm
type Size = int;
//   ^^^^ refused: cannot rename `Size` to `size_t`: `size_t` at `main.clm:4:1` would stand for something else
type Other = int;

size_t count(Size s) { return 1; }
|};
  [%expect {| |}]

let%expect_test "a label" =
  check_rename ~new_name:"outer"
    {|//- /main.clm
int f(int n) {
//        ^ n
    outer: while (n > 0) {
//                ^ n
        while (true) { n -= 1; continue outer; }
//                     ^ n
    }
    return n;
//         ^ n
}
|};
  [%expect {| |}]

let%expect_test "an alias that captures with the same module" =
  check_rename ~new_name:"t"
    {|//- /main.clm
module s { int x = 1; }
module u = s;
//     ^ u
module m {
    module t = s;
    int f() { return t::x + u::x; }
//                          ^ u
}
|};
  [%expect {| |}]

let%expect_test "an alias that captures with another module" =
  check_rename ~new_name:"t"
    {|//- /main.clm
module s { int x = 1; }
module r { int x = 1; }
module u = s;
//     ^ refused: cannot rename `u` to `t`: `u` at `main.clm:6:29` would stand for something else
module m {
    module t = r;
    int f() { return t::x + u::x; }
}
|};
  [%expect {| |}]

let%expect_test "what moves with a longer name, in several files" =
  check_rename ~new_name:"quantity"
    {|//- /lib.clmi
module type Any { type Key; }
type Size = struct { int n; };
//                       ^ n

module type CellOf {
    type Cell = struct { int key; };

    int checks;
}

module cell(elem : Any) : CellOf;

type Point = struct { int x; int y; };
//- /lib.clm
module cell(elem : Any) {
    int checks = 0;
}
//- /main.clm
module lib = #include "lib";

module ints { type Key = int; }
module a = lib::cell(ints);

int sum(lib::Size s, lib::Point p, a::Cell c) {
    type Pair = struct { int left; int right; };
    Pair pair = { .left = s.n, .right = p.y };
//                          ^ n
    return s.n + pair.left + pair.right + p.x + c.key + a::checks;
//           ^ n
}
|};
  [%expect {| |}]

let%expect_test "a name of a C header" =
  check_rename ~new_name:"abs"
    {|//- /main.clm
module c = #include "<stdlib.h>";
using module c;

int total(int n) { return n; }
//  ^^^^^ refused: cannot rename `total` to `abs`: `abs` at `main.clm:6:18` would stand for something else

int f() { return abs(1) + total(2); }
|};
  [%expect {| |}]

let%expect_test "a name of a C header that nothing uses" =
  check_rename ~new_name:"abs"
    {|//- /main.clm
module c = #include "<stdlib.h>";
using module c;

int total(int n) { return n; }
//  ^^^^^ total

int f() { return total(2); }
//               ^^^^^ total
|};
  [%expect {| |}]

let%expect_test "a name in backticks" =
  check_rename ~new_name:"count"
    {|//- /main.clm
int `while` = 1;
//  ^^^^^^^ refused: cannot rename `while` to `count`: `while` at `main.clm:3:29` would stand for what `main.clm:3:13` declares

int add(int count) { return `while` + count; }
|};
  [%expect {| |}]

let%expect_test "a type of a module matched by name" =
  check_rename ~new_name:"Value"
    {|//- /main.clm
module type Ord {
    type Key;
//       ^^^ Key
    int compare(Key a, Key b);
//              ^^^ Key
//                     ^^^ Key
}

module ints {
    type Key = int;
//       ^^^ Key
    int compare(int a, int b) { return a - b; }
}

module s : Ord<Key = int> = ints;
//             ^^^ Key
|};
  [%expect {| |}]

let%expect_test "a capture that changes the type of another name" =
  check_rename ~new_name:"b"
    {|//- /main.clm
type A = struct { int x; };
type B = struct { int x; };
A a = { 1 };
//^ refused: cannot rename `a` to `b`: `a` at `main.clm:6:17` would stand for what `main.clm:5:9` declares

int f(B b) {
    auto copy = a;
    return copy.x + b.x;
}
|};
  [%expect {| |}]

let%expect_test "a name that main has" =
  check_rename ~new_name:"main"
    {|//- /main.clm
int start() { return 0; }
//  ^^^^^ refused: cannot rename `start` to `main`: it would be an error at `main.clm:2:5`: the name `main` is declared multiple times (`main.clm:1:5`: previous declaration of `main` here)
int main() { return start(); }
|};
  [%expect {| |}]

let%expect_test "two declarations of one block" =
  check_rename ~new_name:"b"
    {|//- /main.clm
int f() {
    int a = 1;
//      ^ refused: cannot rename `a` to `b`: it would be an error at `main.clm:3:9`: the name `b` is declared multiple times (`main.clm:2:9`: previous declaration of `b` here)
    int b = 2;
    return a + b;
}
|};
  [%expect {| |}]

let%expect_test "the initializer of what has the new name" =
  check_rename ~new_name:"b"
    {|//- /main.clm
int f(int a) {
//        ^ refused: cannot rename `a` to `b`: `a` at `main.clm:2:15` would stand for what `main.clm:2:11` declares
    { int b = a; a = b; }
    return a;
}
|};
  [%expect {| |}]

let%expect_test "an enumerator in a case" =
  check_rename ~new_name:"Green"
    {|//- /main.clm
type Kind = enum { Red, Blue };
//                 ^^^ Red

int f(Kind k) {
    switch (k) {
        case Red: return 1;
//           ^^^ Red
        case Blue: return 2;
    }
}
|};
  [%expect {| |}]

let%expect_test "a parameter of a function of the interface" =
  (* a rename changes it in one file, and the two must agree *)
  check_rename ~new_name:"count"
    {|//- /lib.clmi
int twice(int n);
//- /lib.clm
int twice(int n) { return n * 2; }
//            ^ refused: cannot rename `n` to `count`: it would be an error at `lib.clm:1:15`: `twice` redeclared with a different name for a parameter
|};
  [%expect {| |}]

let%expect_test "the same name again in a using of two modules" =
  (* nothing uses `count`, so it can be ambiguous *)
  check_rename ~new_name:"count"
    {|//- /one.clm
int total = 1;
//  ^^^^^ total
//- /two.clm
int count = 2;
//- /main.clm
module one = #include "one";
module two = #include "two";
using module one;
using module two;

int twice() { return 2; }
|};
  [%expect {| |}]

let%expect_test "a parameter of an argument of a functor, in another file" =
  (* the names of the parameters are compared where `ints` is matched *)
  check_rename ~new_name:"left"
    {|//- /ords.clm
module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; }
//                  ^ refused: cannot rename `a` to `left`: it would be an error at `main.clm:3:24`: `compare` does not name its parameters as in the module type
//                                     ^ refused: cannot rename `a` to `left`: it would be an error at `main.clm:3:24`: `compare` does not name its parameters as in the module type
}
//- /lib.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module sorted(elem : Ord) {
    int first(elem::Key x, elem::Key y) { return elem::compare(x, y); }
}
//- /main.clm
module lib = #include "lib";
module ords = #include "ords";
module s = lib::sorted(ords::ints);

int main() { return s::first(5, 1); }
|};
  [%expect {| |}]

let%expect_test "a parameter of a constexpr function of an interface" =
  (* `ints` is matched in `main.clm` *)
  check_rename ~new_name:"left"
    {|//- /ints.clmi
constexpr int next(int a) { return a + 1; }
//                     ^ refused: cannot rename `a` to `left`: it would be an error at `main.clm:7:19`: `next` does not name its parameters as in the module type
//- /main.clm
module ints = #include "ints";

module type Next {
    int next(int a);
}

module s : Next = ints;
|};
  [%expect {| |}]

let%expect_test "a parameter of a file that is a module of an interface" =
  (* `lib.clm` gives `ints` for the module of `lib.clmi` *)
  check_rename ~new_name:"left"
    {|//- /ints.clm
type Key = int;

int compare(int a, int b) { return a - b; }
//              ^ refused: cannot rename `a` to `left`: it would be an error at `lib.clm:1:15`: `compare` does not name its parameters as in the module type
//- /lib.clmi
module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module ints : Ord;
//- /lib.clm
module ints = #include "ints";
|};
  [%expect {| |}]

let%expect_test "a struct in the type of a parameter" =
  check_rename ~new_name:"left"
    {|//- /lib.clm
int first(struct { int x; } p) { return p.x; }
//                     ^ x
//                                        ^ x
//- /main.clm
module lib = #include "lib";

int twice() { return lib::first({ .x = 1 }); }
//                                 ^ x
|};
  [%expect {| |}]

let%expect_test "a local, where a file that includes its file has errors" =
  (* nothing outside of the body can name or see `next`, but `a` is a part of the type *)
  check_rename ~new_name:"left"
    {|//- /lib.clm
int twice(int a) {
//            ^ refused: cannot rename while `main.clm` has errors
    int next = a;
//      ^^^^ next
    return next * 2;
//         ^^^^ next
}
//- /main.clm
module lib = #include "lib";

int f() { return missing; }
//               ^^^^^^^ error: cannot find `missing` in this scope
|};
  [%expect {| |}]
