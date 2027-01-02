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
