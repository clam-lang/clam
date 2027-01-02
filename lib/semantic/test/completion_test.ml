(* [Completion.at], at the cursors of a fixture of [Test_fixture]: each
   `offers:` is all that is offered with the cursor at its `|`. The errors are
   those of the text as it is, without what completion puts in it. *)

open Fixture_queries

let%expect_test "what an interface shows, in a type and in an expression" =
  (* `hidden` is only in the `.clm` *)
  check_completion
    {|//- /shape.clmi
type Point = struct { int x; int y; };
constexpr int limit = 3;
int sum(Point* p);
int count;
//- /shape.clm
int count = 0;

int hidden() { return 1; }

int sum(Point* p) { return p.x + hidden(); }
//- /main.clm
module shape = #include "shape";

shape:: origin = { 0, 0 };
//     | offers: Point type, count variable, limit constant, sum function
//      ^^^^^^ error: cannot find `origin` in module `shape`
//             ^ error: expected a variable name, found `=`

int first(shape::* p) { return shape::; }
//        ^^^^^ error: cannot find `shape` in this scope
//             ^^ error: expected `,` or `)`, found `::`
//               | offers: Point type, count variable, limit constant, sum function
//                             ^^^^^ error: cannot find `shape` in this scope
//                                  ^^ error: expected `;`, found `::`
//                                    | offers: Point type, count variable, limit constant, sum function
|}

let%expect_test "a half-written word, and a cursor in a word" =
  check_completion
    {|//- /shape.clm
int sum(int a) { return a; }
//- /main.clm
module shape = #include "shape";

int first() { return shape::su; }
//                          ^^ error: cannot find `su` in module `shape`
//                           | offers for su: sum function
//                            | offers for su: sum function
int second() { return shape::sum(1); }
//                           | offers: sum function
//                            | offers for sum: sum function
//                              | offers for sum: sum function
int third() { return shape::if; }
//                   ^^^^^ error: cannot find `shape` in this scope
//                        ^^ error: expected `;`, found `::`
//                            | offers for if: sum function
//                            ^ error: expected `(`, found `;`
int fourth() { return shape::`if; }
//                           ^^^ error: cannot find `if` in module `shape`
//                           ^^^ error: unterminated raw identifier
//                              | offers for `if: sum function
|}

let%expect_test "an unfinished line with more code after it" =
  (* `shape::` and then `total = 1;` is read as the type `shape::total`, and
     `int last` after it as the start of a declaration *)
  check_completion
    {|//- /shape.clm
int sum(int a) { return a; }
//- /main.clm
module shape = #include "shape";

int first() {
    shape::
//  ^^^^^ error: cannot find `shape` in this scope
//       ^^ error: expected `;`, found `::`
//         | offers: sum function
    return 1;
}

int second() {
    int total = 0;
    shape::
//         | offers: sum function
    total = 1;
//  ^^^^^ error: cannot find `total` in module `shape`
    return total;
}

int third(int a) {
    if (shape::
//      ^^^^^ error: cannot find `shape` in this scope
//           ^^ error: expected `)`, found `::`
//             | offers: sum function
    return a;
}

shape::
^^^^^ // error: cannot find `shape` in this scope
//   ^^ error: expected a variable name, found `::`
//     | offers: sum function
int last() { return 1; }
|}

let%expect_test "an unfinished line at the end of the file" =
  check_completion
    {|//- /shape.clm
int sum(int a) { return a; }
//- /main.clm
module shape = #include "shape";

int first() { return shape::
//                   ^^^^^ error: cannot find `shape` in this scope
//                        ^^ error: expected `;`, found `::`
//                          | offers: sum function
//                           | error: expected `}`, found the end of the file
|}

let%expect_test "in the places that an expression can have" =
  check_completion
    {|//- /shape.clm
int sum(int a) { return a; }
//- /main.clm
module shape = #include "shape";

type Pair = struct { shape:: first; };
//                          | offers: sum function
//                           ^^^^^ error: cannot find `first` in module `shape`
//                                ^ error: expected a member name, found `;`
type Color = enum { RED = shape::, GREEN };
//                        ^^^^^ error: cannot find `shape` in this scope
//                             ^^ error: expected `,` or `}`, found `::`
//                               | offers: sum function

int first(int a) {
    for (int i = shape::; i < 3; i++) { }
//               ^^^^^ error: cannot find `shape` in this scope
//                    ^^ error: expected `;`, found `::`
//                      | offers: sum function
    auto cast = (shape::)a;
//               ^^^^^ error: cannot find `shape` in this scope
//                    ^^ error: expected `)`, found `::`
//                      | offers: sum function
//                       ^ error: expected `;`, found `a`
    a = 1 + shape::;
//          ^^^^^ error: cannot find `shape` in this scope
//               ^^ error: expected `;`, found `::`
//                 | offers: sum function
    return first(shape::);
//         ^^^^^^^^^^^^^^ error: this function takes 1 argument but 2 arguments were supplied
//               ^^^^^ error: cannot find `shape` in this scope
//                    ^^ error: expected `,` or `)`, found `::`
//                      | offers: sum function
}
|}

let%expect_test "in the paths of modules and module types" =
  check_completion
    {|//- /coll.clm
module type Any { type Key; }

module ints { type Key = int; }

module cell(elem : Any) { int calls = 0; }

int size = 0;
//- /main.clm
module coll = #include "coll";

module a = coll::;
//             ^^ error: expected `;`, found `::`
//               | offers: cell functor, ints module
module b = coll::cell(coll::in);
//                 | offers for cell: cell functor, ints module
//                          ^^ error: cannot find module `in` in module `coll`
//                            | offers for in: ints module
module c : coll::An = coll::ints;
//               ^^ error: cannot find module type `An` in module `coll`
//                 | offers for An: Any module type, ints module
module d : coll::Any<Key = coll::> = coll::ints;
//                             ^^ error: expected `,` or `>`, found `::`
//                               | offers: ints module, size variable
module pair(elem : coll::) { }
//                 ^^^^ error: `coll` is used before it is defined
//                     ^^ error: expected `,` or `)`, found `::`
//                       | offers: Any module type, ints module
module type Again = coll::;
//                  ^^^^ error: `coll` is used before it is defined
//                      ^^ error: expected `;`, found `::`
//                        | offers: Any module type, ints module
using coll::;
//          | offers: Any module type, cell functor, ints module, size variable
//          ^ error: expected a name or `{`, found `;`
using module coll::;
//               ^^ error: expected `;`, found `::`
//                 | offers: ints module
|}

let%expect_test "a name before the last of a path is a module" =
  check_completion
    {|//- /main.clm
module outer {
    module inner { int depth = 1; }

    int size = 0;
}

int first() { return outer::inner::depth; }
//                            | offers for inner: inner module
//                                   | offers for depth: depth variable
|}

let%expect_test "aliases, modules in modules, and a `using`" =
  check_completion
    {|//- /draw.clm
module shape {
    type Point = struct { int x; int y; };

    module deep { int depth = 1; }
}
//- /main.clm
module draw = #include "draw";
module again = draw::shape;
using module draw;
using again::deep;

int first() { return draw::; }
//                   ^^^^ error: cannot find `draw` in this scope
//                       ^^ error: expected `;`, found `::`
//                         | offers: shape module
int second() { return draw::shape::; }
//                          ^^^^^ error: cannot find `shape` in module `draw`
//                               ^^ error: expected `;`, found `::`
//                                 | offers: Point type, deep module
int third() { return again::; }
//                   ^^^^^ error: cannot find `again` in this scope
//                        ^^ error: expected `;`, found `::`
//                          | offers: Point type, deep module
int fourth() { return shape::; }
//                    ^^^^^ error: cannot find `shape` in this scope
//                         ^^ error: expected `;`, found `::`
//                           | offers: Point type, deep module
int fifth() { return deep::; }
//                   ^^^^ error: cannot find `deep` in this scope
//                       ^^ error: expected `;`, found `::`
//                         | offers: depth variable
|}

let%expect_test "a parameter of a functor, and what a functor makes" =
  check_completion
    {|//- /main.clm
module type Ord {
    type Key;
    int compare(Key a, Key b);
    module order : { int rank; };
}

module sorted(elem : Ord) {
    type Box = struct { elem:: key; };
//                            | offers: Key type, compare function, order module
//                             ^^^ error: cannot find `key` in module `elem`
//                                ^ error: expected a member name, found `;`
    module own { int secret = 1; }

    int calls = 0;

    int first() { return elem::order::; }
//                             ^^^^^ error: cannot find `order` in module `elem`
//                                  ^^ error: expected `;`, found `::`
//                                    | offers: rank variable
    int second() { return own::; }
//                        ^^^ error: cannot find `own` in this scope
//                           ^^ error: expected `;`, found `::`
//                             | offers: secret variable
}

module use(ints : Ord) {
    module a = sorted(ints);

    int first() { return a::; }
//                       ^ error: cannot find `a` in this scope
//                        ^^ error: expected `;`, found `::`
//                          | offers: Box type, calls variable, first function, own module, second function
}
|}

let%expect_test "a module with a module type shows what that declares" =
  check_completion
    {|//- /main.clm
module ints {
    type Key = int;

    int hidden = 1;
}

module sealed : { type Key; } = ints;

int first() { return ints::; }
//                   ^^^^ error: cannot find `ints` in this scope
//                       ^^ error: expected `;`, found `::`
//                         | offers: Key type, hidden variable
int second() { return sealed::; }
//                    ^^^^^^ error: cannot find `sealed` in this scope
//                          ^^ error: expected `;`, found `::`
//                            | offers: Key type
|}

let%expect_test "a C header, without what Clam cannot use" =
  (* `TWICE`, `scale` and `before` cannot be used. A tag, as `point`, is not
     offered yet, and `type` is a keyword. *)
  check_completion
    {|//- /main.clm
module c = #include "shape.h";
module lib {
    module inner = c;
}

int first() { return c::; }
//                   ^ error: cannot find `c` in this scope
//                    ^^ error: expected `;`, found `::`
//                      | offers: LIMIT constant, `type` variable, area function, point_t type
int second() { return lib::inner::; }
//                         ^^^^^ error: cannot find `inner` in module `lib`
//                              ^^ error: expected `;`, found `::`
//                                | offers: LIMIT constant, `type` variable, area function, point_t type
int third(struct c::* p) { return 1; }
//                ^^ error: expected `,` or `)`, found `::`
//                  | offers: nothing
//- /shape.h closed
#define LIMIT 10
#define TWICE(x) ((x) * 2)
struct point { int x; };
typedef struct point point_t;
int area(struct point* p);
extern int type;
_Complex double scale(_Complex double x);
__attribute__((unavailable("use `area`"))) int before(void);
|}

let%expect_test "a macro of a C header has its own name" =
  check_completion
    {|//- /main.clm
module h = #include "h.h";

int first() { return h::; }
//                   ^ error: cannot find `h` in this scope
//                    ^^ error: expected `;`, found `::`
//                      | offers: ABS function, COUNTER variable, FIRST constant, LIMIT constant, S1 constant, absolute function, counter variable
using h::CO;
//       ^^ error: cannot find `CO` in module `h`
//         | offers for CO: ABS function, COUNTER variable, FIRST constant, LIMIT constant, S1 constant, absolute function, counter variable
//- /h.h closed
int counter;
int absolute(int x);
enum e { S1 };
#define COUNTER counter
#define ABS absolute
#define FIRST S1
#define LIMIT 10
|}

let%expect_test "something `static` of a C header, where its copy is" =
  (* `counter`, `next` and `NEXT` are only in the C file of the file that
     includes the header itself. The code of a functor is in another one. *)
  check_completion
    {|//- /lib.clm
module h = #include "h.h";
//- /again.clm
module lib = #include "lib";
using lib::h::; // only a use of `counter` is an error
//            | offers: NEXT variable, counter variable, limit variable, next function, one function, plain function
//            ^ error: expected a name or `{`, found `;`
//- /main.clm
module lib = #include "lib";
module h = #include "h.h";
module type Counts { int counter; }
module own : Counts = h;

int first() { return h::; }
//                   ^ error: cannot find `h` in this scope
//                    ^^ error: expected `;`, found `::`
//                      | offers: NEXT variable, counter variable, limit variable, next function, one function, plain function
int second() { return lib::h::; }
//                         ^ error: cannot find `h` in module `lib`
//                          ^^ error: expected `;`, found `::`
//                            | offers: limit variable, one function, plain function
int third() { return own::; }
//                   ^^^ error: cannot find `own` in this scope
//                      ^^ error: expected `;`, found `::`
//                        | offers: counter variable
module cell(elem : Counts) {
    module inner {
        int first() { return h::; }
//                           ^ error: cannot find `h` in this scope
//                            ^^ error: expected `;`, found `::`
//                              | offers: limit variable, one function, plain function
        int second() { return own::; }
//                            ^^^ error: cannot find `own` in this scope
//                               ^^ error: expected `;`, found `::`
//                                 | offers: nothing
        int third() { return elem::; }
//                           ^^^^ error: cannot find `elem` in this scope
//                               ^^ error: expected `;`, found `::`
//                                 | offers: counter variable
    }
}
//- /h.h closed
static int counter = 5;
static const int limit = 9;
#define NEXT (counter + 1)
static int next(void) { static int n; return ++n; }
static inline int one(void) { return 1; }
int plain(void);
|}

let%expect_test "a word that starts at the cursor stays" =
  (* it is not a part of the path: in `outer::` and then `inner::depth`, the
     path can end at the cursor, so `size` is offered too *)
  check_completion
    {|//- /shape.clm
type Point = struct { int x; };
//- /main.clm
module shape = #include "shape";

int first(shape:: p) { return 1; }
//                | offers: Point type
//                ^ error: cannot find `p` in module `shape`
int second(shape::Point p) { return shape::x; }
//               | offers: nothing
//                                         | offers: Point type
//                                         ^ error: cannot find `x` in module `shape`
int third() { return shape::3; }
//                   ^^^^^ error: cannot find `shape` in this scope
//                        ^^ error: expected `;`, found `::`
//                          | offers: Point type
module outer {
    module inner { int depth = 1; }

    int size = 0;
}
int fourth() { return outer::inner::depth; }
//                           | offers: inner module, size variable
|}

let%expect_test "nothing at the second path of two that are not finished" =
  check_completion
    {|//- /shape.clm
int sum(int a) { return a; }
//- /main.clm
module shape = #include "shape";

int first() { return shape:: + shape::; }
//                   ^^^^^ error: cannot find `shape` in this scope
//                        ^^ error: expected `;`, found `::`
//                          | offers: sum function
//                                    | offers: nothing
|}

let%expect_test "nothing where the token before the word is no `::`" =
  check_completion
    {|//- /shape.clm
int sum(int a) { return a; }
//- /main.clm
module shape = #include "shape";

int first(int a) {
    // shape::sum
//            | offers: nothing
    auto text = c"shape::";
//                       | offers: nothing
    a = shape::sum(a);
//         | offers: nothing
//           | offers: nothing
    a = a;
//      | offers: nothing
    a = shape:;
//      ^^^^^ error: cannot find `shape` in this scope
//           ^ error: expected `;`, found `:`
//            | offers: nothing
    return a;
}
|}

let%expect_test "nothing after what is no module" =
  check_completion
    {|//- /main.clm
module z = coll::;
//         ^^^^ error: `coll` is used before it is defined
//             ^^ error: expected `;`, found `::`
//               | offers: nothing
module coll {
    module type Any { type Key; }

    module cell(elem : Any) { int calls = 0; }

    module ints { type Key = int; }

    type Point = struct { int x; };
}

int first() { return missing::; }
//                   ^^^^^^^ error: cannot find `missing` in this scope
//                          ^^ error: expected `;`, found `::`
//                            | offers: nothing
int second() { return coll::cell::; }
//                          ^^^^ error: cannot find `cell` in module `coll`
//                              ^^ error: expected `;`, found `::`
//                                | offers: nothing
int third() { return coll::Point::; }
//                   ^^^^^^^^^^^ error: expected a value, found a type
//                              ^^ error: expected `;`, found `::`
//                                | offers: nothing
int fourth() { return coll::cell(coll::ints)::; }
//                                          ^^ error: a functor application cannot be used in a path
//                                            | offers: nothing
int fifth() { return ::; }
//                   ^^ error: expected an expression, found `::`
//                     | offers: nothing
int sixth() { return coll::3; }
//                   ^^^^ error: cannot find `coll` in this scope
//                       ^^ error: expected `;`, found `::`
//                          | offers: nothing
|}

let%expect_test "nothing after a name that two opened modules have" =
  check_completion
    {|//- /main.clm
module a { module inner { int first = 1; } }

module b { module inner { int second = 2; } }

using module a;
using module b;

int first() { return inner::; }
//                   ^^^^^ error: cannot find `inner` in this scope
//                        ^^ error: expected `;`, found `::`
//                          | offers: nothing
int second() { return b::inner::; }
//                       ^^^^^ error: cannot find `inner` in module `b`
//                            ^^ error: expected `;`, found `::`
//                              | offers: second variable
|}

let%expect_test "nothing in code that the compiler does not look at yet" =
  check_completion
    {|//- /main.clm
module shape { type Point = struct { int x; }; }

int first() { return (int)sizeof(shape::); }
//                        ^^^^^^^^^^^^^^^ error: `sizeof` is not implemented yet
//                                    ^^ error: expected `)`, found `::`
//                                      | offers: nothing
using shape::{Poi};
//            ^^^ error: cannot find `Poi` in module `shape`
//               | offers: nothing
|}

(* {1 Members} *)

let%expect_test "the members of a struct, through pointers and in a chain" =
  check_completion
    {|//- /main.clm
type Point = struct { int x; int y; };
type Line = struct { Point from; Point* to; };

Point make() { return { 1, 2 }; }

int sum(Line line, Line* p, Line** pp, Point[3] points, Point[] slice, int n) {
    n = line.;
//           | offers: from member, to member
//           ^ error: expected a member name, found `;`
    n = p.;
//        | offers: from member, to member
//        ^ error: expected a member name, found `;`
    n = pp.;
//         | offers: from member, to member
//         ^ error: expected a member name, found `;`
    n = p.from.;
//             | offers: x member, y member
//             ^ error: expected a member name, found `;`
    n = pp.to. + 1;
//            | offers: x member, y member
//             ^ error: expected a member name, found `+`
    n = make().;
//             | offers: x member, y member
//             ^ error: expected a member name, found `;`
    n = points[0].;
//                | offers: x member, y member
//                ^ error: expected a member name, found `;`
    n = slice[n].;
//               | offers: x member, y member
//               ^ error: expected a member name, found `;`
    n = (*p).;
//           | offers: from member, to member
//           ^ error: expected a member name, found `;`
    n = (p).;
//          | offers: from member, to member
//          ^ error: expected a member name, found `;`
    n = sum(line, p, pp, points, slice, p.to.);
//                                           | offers: x member, y member
//                                           ^ error: expected a member name, found `)`
    p. = 3;
//    | offers: from member, to member
//     ^ error: expected a member name, found `=`
    if (p.) { }
//        | offers: from member, to member
//        ^ error: expected a member name, found `)`
    return p.to.;
//              | offers: x member, y member
//              ^ error: expected a member name, found `;`
}
|}

let%expect_test "a half-written member, and a cursor in a word" =
  check_completion
    {|//- /main.clm
type Point = struct { int first; int `type`; };

int f(Point* p) {
    int a = p.fi;
//            ^^ error: no member `fi` on type `Point`
//              | offers for fi: `type` member, first member
    int b = p.fi;
//            ^^ error: no member `fi` on type `Point`
//             | offers for fi: `type` member, first member
    int c = p.first;
//             | offers for first: `type` member, first member
    int d = p. first;
//            | offers: `type` member, first member
    int e = p.first;
//            | offers: `type` member, first member
    int g = p.if;
//            ^^ error: expected a member name, found `if`
//              | offers for if: `type` member, first member
    int h = p.fi(1);
//          ^^^^ error: method calls are not implemented yet
//              | offers for fi: `type` member, first member
    return p . /* the */ fi;
//                       ^^ error: no member `fi` on type `Point`
//                         | offers for fi: `type` member, first member
}
|}

let%expect_test "a variable that has no value yet" =
  check_completion
    {|//- /main.clm
type Point = struct { int x; int y; };
type Line = struct { Point from; Point*? to; };

int f() {
    Line line;
    line.from.;
//       | offers: from member, to member
//            | offers: x member, y member
//            ^ error: expected a member name, found `;`
    Line other;
    int n = other.to.;
//                   | offers with . as !.: x member, y member
//                   ^ error: expected a member name, found `;`
    Point* p;
    p.;
//    | offers: x member, y member
//    ^ error: expected a member name, found `;`
    Point*? q;
    q.;
//    | offers with . as !.: x member, y member
//    ^ error: expected a member name, found `;`
    Point* pointer;
    (*pointer).;
//             | offers: x member, y member
//             ^ error: expected a member name, found `;`
    Point** two;
    (**two).;
//          | offers: x member, y member
//          ^ error: expected a member name, found `;`
    Line* to_line;
    (*to_line).from.;
//                  | offers: x member, y member
//                  ^ error: expected a member name, found `;`
    Point[2] points;
    (points)[0].;
//              | offers: x member, y member
//              ^ error: expected a member name, found `;`
    int[] slice;
    return slice.;
//               | offers: len member, ptr member
//               ^ error: expected a member name, found `;`
}
|}

let%expect_test "an optional, where it can be null and where it is not" =
  check_completion
    {|//- /main.clm
type Node = struct { int value; Node*? next; };

Node*? find(Node* from) { return from.next; }

int f(Node*? p, Node*? q, Node* r, bool b) {
    int a = p.;
//            | offers with . as !.: next member, value member
//            ^ error: expected a member name, found `;`
    a = p.va;
//      ^ error: cannot dereference a pointer that may be null
//          | offers for va with . as !.: next member, value member
    a = p!.;
//         | offers: next member, value member
//         ^ error: expected a member name, found `;`
    a = r.next.;
//             | offers with . as !.: next member, value member
//             ^ error: expected a member name, found `;`
    a = find(r).;
//              | offers with . as !.: next member, value member
//              ^ error: expected a member name, found `;`
    a = find(r).next.;
//                   | offers: nothing
//                   ^ error: expected a member name, found `;`
    if (q == nullptr) {
        return q.;
//               | offers with . as !.: next member, value member
//               ^ error: expected a member name, found `;`
    }
    a = q.;
//        | offers: next member, value member
//        ^ error: expected a member name, found `;`
    a = b && p != nullptr ? p. : 0;
//                            | offers: next member, value member
//                             ^ error: expected a member name, found `:`
    defer a = p.;
//              | offers with . as !.: next member, value member
//              ^ error: expected a member name, found `;`
    if (b) {
        return 1;
    }
    if (p == nullptr) {
        return 2;
    }
    return 0;
}

int g(Node*?* inner, Node**? outer, Node*?*? both) {
    int a = inner.;
//                | offers: nothing
//                ^ error: expected a member name, found `;`
    a = outer.;
//            | offers with . as !.: next member, value member
//            ^ error: expected a member name, found `;`
    a = both.;
//           | offers: nothing
//           ^ error: expected a member name, found `;`
    return (*inner).;
//                  | offers with . as !.: next member, value member
//                  ^ error: expected a member name, found `;`
}
|}

let%expect_test "an arrow" =
  check_completion
    {|//- /main.clm
type Node = struct { int value; Node*? next; };

int f(Node* p, Node*? q, Node n, int a) {
    a = p->;
//       ^^ error: invalid operator `->`
//         | offers with -> as .: next member, value member
//         ^ error: expected a member name, found `;`
    a = p->va;
//       ^^ error: invalid operator `->`
//         ^^ error: no member `va` on type `Node`
//           | offers for va with -> as .: next member, value member
    a = p -> va;
//        ^^ error: invalid operator `->`
//           ^^ error: no member `va` on type `Node`
//             | offers for va with -> as .: next member, value member
    a = p-> /* here */
//       ^^ error: invalid operator `->`
        va;
//      ^^ error: no member `va` on type `Node`
//        | offers for va with -> as .: next member, value member
    a = q->;
//       ^^ error: invalid operator `->`
//         | offers with -> as !.: next member, value member
//         ^ error: expected a member name, found `;`
    a = q->next->;
//       ^^ error: invalid operator `->`
//             ^^ error: invalid operator `->`
//               | offers: nothing
//               ^ error: expected a member name, found `;`
    a = n->;
//       ^^ error: invalid operator `->`
//         | offers with -> as .: next member, value member
//         ^ error: expected a member name, found `;`
    a = a->;
//       ^^ error: invalid operator `->`
//         | offers: nothing
//         ^ error: expected a member name, found `;`
    a = a - >;
//          ^ error: expected an expression, found `>`
//           | offers: nothing
//           ^ error: expected an expression, found `;`
    a = a >;
//         | offers: nothing
//         ^ error: expected an expression, found `;`
    return a--> ;
//            | offers: nothing
//              ^ error: expected an expression, found `;`
}
|}

let%expect_test "anonymous members, unions and slices" =
  check_completion
    {|//- /main.clm
type Value = struct {
    int kind : 3;
    int : 0;
    union {
        int whole;
        struct { int low; struct { int mid; }; int high; };
    };
    const char[] name;
};
type Word = union { int whole; float real; };

int f(Value v, Word* w, int[] xs, int[]* ys, int[4] zs) {
    int a = v.;
//            | offers: high member, kind member, low member, mid member, name member, whole member
//            ^ error: expected a member name, found `;`
    a = w.;
//        | offers: real member, whole member
//        ^ error: expected a member name, found `;`
    a = xs.;
//         | offers: len member, ptr member
//         ^ error: expected a member name, found `;`
    a = ys.l;
//         ^ error: no member `l` on a slice
//          | offers for l: len member, ptr member
    a = v.name.;
//             | offers: len member, ptr member
//             ^ error: expected a member name, found `;`
    a = xs[1..2].;
//               | offers: len member, ptr member
//               ^ error: expected a member name, found `;`
    return zs.;
//            | offers: nothing
//            ^ error: expected a member name, found `;`
}
|}

let%expect_test "what has no members, or none that are known" =
  check_completion
    {|//- /shape.clmi
type Hidden;
type Color = enum { RED, GREEN };
Hidden* make();
//- /main.clm
module shape = #include "shape";

type Either = enum union { int whole; void none; };

int f(shape::Hidden* hidden, int n, Either either, shape::Color color, void* any) {
    n = hidden.;
//             | offers: nothing
//             ^ error: expected a member name, found `;`
    n = shape::make().;
//                    | offers: nothing
//                    ^ error: expected a member name, found `;`
    n = n.;
//        | offers: nothing
//        ^ error: expected a member name, found `;`
    n = either.;
//             | offers: nothing
//             ^ error: expected a member name, found `;`
    n = color.;
//            | offers: nothing
//            ^ error: expected a member name, found `;`
    n = any.;
//          | offers: nothing
//          ^ error: expected a member name, found `;`
    n = f.;
//        | offers: nothing
//        ^ error: expected a member name, found `;`
    n = f().;
//          | offers: nothing
//          ^ error: expected a member name, found `;`
    n = shape.;
//      ^^^^^ error: cannot find `shape` in this scope
//            | offers: nothing
//            ^ error: expected a member name, found `;`
    n = missing.;
//      ^^^^^^^ error: cannot find `missing` in this scope
//              | offers: nothing
//              ^ error: expected a member name, found `;`
    n = nullptr.;
//              | offers: nothing
//              ^ error: expected a member name, found `;`
    return shape::Color.;
//                      | offers: nothing
//                      ^ error: expected a member name, found `;`
}
|}

let%expect_test "a `.` that is no access to a member" =
  check_completion
    {|//- /main.clm
type Point = struct { int x; int y; };

double f(Point p, Point*? q, int[] xs) {
    double a = 1.;
//               | offers: nothing
    a = 1.5;
//        | offers: nothing
    a = .5;
//       | offers: nothing
    int[] part = xs[1..];
//                    | offers: nothing
//                     | offers: nothing
    a = p..;
//       ^^ error: `..` outside of a slicing expression
//         | offers: nothing
    a = q?.;
//        ^ error: expected an expression, found `.`
//         | offers: nothing
    a = q?.x;
//       ^ error: invalid operator `?.`
//          | offers: nothing
    Point b = { . };
//               | offers: nothing
//                ^ error: expected a member name, found `}`
    Point c = { .x = 1, .y = p. };
//                | offers: nothing
//                             | offers: x member, y member
//                              ^ error: expected a member name, found `}`
    // p.
//       | offers: nothing
    const char[] text = "p.";
//                         | offers: nothing
    p. // here
//        | offers: nothing
    ;
//  ^ error: expected a member name, found `;`
    return a;
}

int variadic(int a, ...);
//  ^^^^^^^^ error: `variadic` is declared but not defined
//                  ^^^ error: a function with `...` cannot be declared yet
//                     | offers: nothing
|}

let%expect_test "an unfinished statement with more code after it" =
  check_completion
    {|//- /main.clm
type Point = struct { int x; int y; };

int first(Point* p) {
    int total = 0;
    p.
//    | offers: x member, y member
    total = 2;
//  ^^^^^ error: no member `total` on type `Point`
    return total;
}

int second(Point* p) {
    p.
//    | offers: x member, y member
    return 1;
//  ^^^^^^ error: expected a member name, found `return`
}

int third(Point* p, Point* q) {
    if (p.
//        | offers: nothing
    *q = { 1, 2 };
//  ^ error: expected a member name, found `*`
//     ^ error: cannot use an assignment in an expression
//               ^ error: expected `)`, found `;`
    p.x
//     | error: expected `;`, found `Point`
//     | offers for x: x member, y member
    Point r = *q;
    return first(q.
//                 | offers: x member, y member
    );
//  ^ error: expected a member name, found `)`
}

int after_a_condition(Point* p) {
    if (p.
//        | offers: x member, y member
    p.x = 1;
//      ^ error: cannot use an assignment in an expression
//         ^ error: expected `)`, found `;`
    return 1;
}

int before_a_keyword(Point* p) {
    p.
//    | offers: x member, y member
    while (p.
//  ^^^^^ error: expected a member name, found `while`
//           | offers: x member, y member
    int x = 1;
//  ^^^ error: expected a member name, found `int`
}

int fourth(Point* p) {
    p.
//    | offers: x member, y member
    (*p).x = 1;
//  ^ error: expected a member name, found `(`
    return p.
//           | offers: x member, y member
//            | error: expected a member name, found the end of the file
|}

let%expect_test
    "an unfinished expression before an assignment to `*r` or `(...)`" =
  (* The two lines are read as one expression with an assignment in it, which
     the checker does not look into. *)
  check_completion
    {|//- /main.clm
type Point = struct { int x; int y; };

int print(int n) { return n; }

int initializer(Point* p, int* r) {
    int k = p.
//            | offers: nothing
    *r = 1;
//  ^ error: expected a member name, found `*`
//     ^ error: cannot use an assignment in an expression
    return k;
}

int assigned(Point* p, int* r, int k) {
    k = p.
//        | offers: nothing
    *r = 1;
//  ^ error: expected a member name, found `*`
//     ^ error: cannot use an assignment in an expression
    return k;
}

int returned(Point* p, int* r) {
    return p->
//          ^^ error: invalid operator `->`
//            | offers: nothing
    *r = 1;
//  ^ error: expected a member name, found `*`
//     ^ error: cannot use an assignment in an expression
}

int argument(Point* p, int* r) {
    print(p.
//          | offers: nothing
    *r = 1;
//  ^ error: expected a member name, found `*`
//     ^ error: cannot use an assignment in an expression
//        ^ error: expected `,` or `)`, found `;`
    return 1;
}

int before_parentheses(Point* p, Point* q) {
    int k = p.
//            | offers: nothing
    (*q).x = 1;
//  ^ error: expected a member name, found `(`
//         ^ error: cannot use an assignment in an expression
    return k;
}

int a_statement(Point* p, Point* q) {
    p.
//    | offers: x member, y member
    (*q).x = 1;
//  ^ error: expected a member name, found `(`
    return 1;
}
|}

let%expect_test "in a functor" =
  check_completion
    {|//- /main.clm
module type Any {
    type Key;
    type Box = struct { Key* key; int count; };
    Box make(Key* key);
}

module holds(elem : Any) {
    type Pair = struct { elem::Box one; elem::Key* two; };

    int f(elem::Box b, elem::Key* key, Pair*? pair) {
        int n = b.;
//                | offers: count member, key member
//                ^ error: expected a member name, found `;`
        n = elem::make(key).;
//                          | offers: count member, key member
//                          ^ error: expected a member name, found `;`
        n = b.key.;
//                | offers: nothing
//                ^ error: expected a member name, found `;`
        return pair.;
//                  | offers with . as !.: one member, two member
//                  ^ error: expected a member name, found `;`
    }
}

module ints {
    type Key = int;
    type Box = struct { int* key; int count; };

    Box make(int* key) { return { key, 1 }; }
}

module held = holds(ints);

int g(held::Pair p) {
    return p.one.;
//               | offers: count member, key member
//               ^ error: expected a member name, found `;`
}
|}

let%expect_test "a struct of a C header, and of another file" =
  check_completion
    {|//- /point.h closed
struct point { int x; union { int y; float z; }; unsigned flag : 1; };
typedef struct { struct point from; struct point *to; double (*odd)(double); } line;
typedef struct { int x; double _Complex odd; } unknown;
struct opaque;
struct opaque *hidden(void);
//- /shape.clmi
type Size = struct { int width; int height; };
constexpr int area(Size size) { return size.; }
//                                          | offers: height member, width member
//                                          ^ error: expected a member name, found `;`
//- /main.clm
module c = #include "point.h";
module shape = #include "shape";

int f(c::line* line, struct c::point*? p, c::unknown* unknown, shape::Size size) {
    int n = line.;
//               | offers: from member, odd member, to member
//               ^ error: expected a member name, found `;`
    n = line.from.;
//                | offers: flag member, x member, y member, z member
//                ^ error: expected a member name, found `;`
    n = line.to.;
//              | offers with . as !.: flag member, x member, y member, z member
//              ^ error: expected a member name, found `;`
    n = p.;
//        | offers with . as !.: flag member, x member, y member, z member
//        ^ error: expected a member name, found `;`
    n = unknown.;
//             | offers: nothing
//              ^ error: expected a member name, found `;`
    n = c::hidden().;
//                  | offers: nothing
//                  ^ error: expected a member name, found `;`
    return size.;
//              | offers: height member, width member
//              ^ error: expected a member name, found `;`
}
|}

let%expect_test "in every place that has code" =
  check_completion
    {|//- /main.clm
type Point = struct { int x; int y; };

Point origin = { 1, 2 };
constexpr Point start = { 1, 2 };
//                      ^^^^^^^^ error: a `constexpr` constant of type `Point` is not implemented yet
int copy = start.;
//               | offers: nothing
//               ^ error: expected a member name, found `;`
int[start.] cells = {};
//        | offers: nothing
//        ^ error: expected a member name, found `]`
constexpr int twice(Point p) { return p. * 2; }
//                                      | offers: x member, y member
//                                       ^ error: expected a member name, found `*`
int[twice({ 1, 2 })] more = {};

int f(Point* p) {
    type Local = struct { int inside; Point point; };
    Local local = { 1, { 2, 3 } };
    for (int i = local.; i < p.; i++) { }
//                     | offers: inside member, point member
//                     ^ error: expected a member name, found `;`
//                             | offers: x member, y member
//                             ^ error: expected a member name, found `;`
    switch (p.) { default: break; }
//            | offers: x member, y member
//            ^ error: expected a member name, found `)`
    while (origin.) { }
//                | offers: x member, y member
//                ^ error: expected a member name, found `)`
    return 1;
    return local.point.;
//                     | offers: x member, y member
//                     ^ error: expected a member name, found `;`
}

int g(Point* p) {
    size_t size = sizeof(p.);
//                ^^^^^^^^^^ error: `sizeof` is not implemented yet
//                         | offers: nothing
//                         ^ error: expected a member name, found `)`
    return 1;
}
|}

let%expect_test "an item that is taken, and what is then wrong" =
  print_completed
    {|//- /main.clm
type Node = struct { int value; Node*? next; int `type`; };

Node*? find(Node* from) { return from.next; }

int f(Node*? p, Node** r, Node**? outer, bool b) {
    int a = p.;
//            | value
    a = p->va;
//           | value
    a = p-> // why
        va;
//        | value
    a = p // why
        .;
//       | value
    a = r.next.;
//             | value
    a = find(*r).;
//               | type
    a = find(*r)!.next -> ;
//                        | value
    a = -p.;
//         | value
    a = outer.;
//            | value
    a = r->;
//         | value
    defer a = p.;
//              | value
    if (b) {
        return 1;
    }
    if (p == nullptr) {
        return 2;
    }
    a = p->;
//         | value
    return p.;
//           | value
}
|};
  [%expect
    {|
    type Node = struct { int value; Node*? next; int `type`; };

    Node*? find(Node* from) { return from.next; }

    int f(Node*? p, Node** r, Node**? outer, bool b) {
        int a = p!.value;
        a = p!.value;
        a = p!. // why
            value;
        a = p // why
            !.value;
        a = r.next!.value;
        a = find(*r)!.`type`;
        a = find(*r)!.next !. value;
        a = -p!.value;
        a = outer!.value;
        a = r.value;
        defer a = p!.value;
        if (b) {
            return 1;
        }
        if (p == nullptr) {
            return 2;
        }
        a = p.value;
        return p.value;
    }
    |}]

let%expect_test "members are in the order of their declaration, each once" =
  print_offered
    {|//- /main.clm
type Value = struct {
    int zero;
    union {
        int one;
        struct { int two; struct { int three; }; int four; };
        float five;
    };
    int a_last;
};
type Twice = struct { int x; union { int y; int x; }; int y; };

int f(Value v, Twice* t, int[] xs) {
    int a = v.;
//            | nested
    a = t.;
//        | declared twice
    return xs.;
//            | slice
}
|};
  [%expect
    {|
    nested: zero, one, two, three, four, five, a_last
    declared twice: x, y
    slice: ptr, len
    |}]

let%expect_test "a struct that is being read" =
  (* `size` is checked while the members of `Buf` are read, which need it. There
     is no other error than that `p` has no value: the types are as they would be
     without the `p.`. *)
  check_completion
    {|//- /main.clm
type Buf = struct { int[size()] cells; int last; };

constexpr int size() {
    Buf* p;
    Buf*? q = nullptr;
    int a = p.last;
//          ^ error: used variable `p` is possibly uninitialized
//            | offers: cells member, last member
    a = q.last;
//      ^ error: cannot dereference a pointer that may be null
//        | offers with . as !.: cells member, last member
    return 1;
}
|}

let%expect_test "a deferred statement, where the exits know different things" =
  print_completed
    {|//- /main.clm
type Point = struct { int x; int y; };

int null_at_the_end(Point*? p, Point*? q) {
    int a = 0;
    if (p == nullptr) {
        return 0;
    }
    defer a = p.;
//              | x
    p = q;
    return 1;
}

int null_at_the_start(Point*? p) {
    int a = 0;
    defer a = p.;
//              | x
    if (p == nullptr) {
        return 0;
    }
    return 1;
}
|};
  [%expect
    {|
    type Point = struct { int x; int y; };

    int null_at_the_end(Point*? p, Point*? q) {
        int a = 0;
        if (p == nullptr) {
            return 0;
        }
        defer a = p!.x;
        p = q;
        return 1;
    }

    int null_at_the_start(Point*? p) {
        int a = 0;
        defer a = p!.x;
        if (p == nullptr) {
            return 0;
        }
        return 1;
    }
    |}]
