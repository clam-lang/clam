(* [Name_kinds.in_file]: each name with its kind, as a mark under it. *)

open Fixture_queries

let%expect_test "the example of name_kinds.mli" =
  print_name_kinds
    {|//- /shape.clmi
type Point = struct { int x; int y; };
int sum(Point* p);
//- /main.clm
module shape = #include "shape";

constexpr int LIMIT = 3;

int area(shape::Point* p) {
    auto copy = *p;
    return shape::sum(p) + copy.x + LIMIT;
}
|};
  [%expect
    {|
    //- /shape.clmi
    type Point = struct { int x; int y; };
    //   ^^^^^ type declared
    //                        ^ member declared
    //                               ^ member declared
    int sum(Point* p);
    //  ^^^ function declared
    //      ^^^^^ type
    //- /main.clm
    module shape = #include "shape";
    //     ^^^^^ module

    constexpr int LIMIT = 3;
    //            ^^^^^ constant declared readonly

    int area(shape::Point* p) {
    //  ^^^^ function declared
    //       ^^^^^ module
    //              ^^^^^ type
    //                     ^ parameter declared
        auto copy = *p;
    //       ^^^^ variable declared
    //               ^ parameter
        return shape::sum(p) + copy.x + LIMIT;
    //         ^^^^^ module
    //                ^^^ function
    //                    ^ parameter
    //                         ^^^^ variable
    //                              ^ member
    //                                  ^^^^^ constant readonly
    }
    |}]

let%expect_test "modules, functors and module types" =
  print_name_kinds
    {|module type Ord {
    type Key;
    int compare(Key a, Key b);
}

module ints {
    type Key = int;

    int compare(int a, int b) { return a - b; }
}

module cell(elem : Ord) {
    int calls = 0;

    int same(elem::Key a, elem::Key b) { return elem::compare(a, b); }
}

module a = cell(ints);
module b = a;

int use() { return a::same(1, 2) + b::calls; }
|};
  [%expect
    {|
    module type Ord {
    //          ^^^ module type declared
        type Key;
    //       ^^^ type declared abstract
        int compare(Key a, Key b);
    //      ^^^^^^^ function declared
    //              ^^^ type abstract
    //                     ^^^ type abstract
    }

    module ints {
    //     ^^^^ module declared
        type Key = int;
    //       ^^^ type declared

        int compare(int a, int b) { return a - b; }
    //      ^^^^^^^ function declared
    //                  ^ parameter declared
    //                         ^ parameter declared
    //                                     ^ parameter
    //                                         ^ parameter
    }

    module cell(elem : Ord) {
    //     ^^^^ functor declared
    //          ^^^^ module declared
    //                 ^^^ module type
        int calls = 0;
    //      ^^^^^ variable declared

        int same(elem::Key a, elem::Key b) { return elem::compare(a, b); }
    //      ^^^^ function declared
    //           ^^^^ module
    //                 ^^^ type abstract
    //                     ^ parameter declared
    //                        ^^^^ module
    //                              ^^^ type abstract
    //                                  ^ parameter declared
    //                                              ^^^^ module
    //                                                    ^^^^^^^ function
    //                                                            ^ parameter
    //                                                               ^ parameter
    }

    module a = cell(ints);
    //     ^ module declared
    //         ^^^^ functor
    //              ^^^^ module
    module b = a;
    //     ^ module
    //         ^ module

    int use() { return a::same(1, 2) + b::calls; }
    //  ^^^ function declared
    //                 ^ module
    //                    ^^^^ function
    //                                 ^ module
    //                                    ^^^^^ variable
    |}]

let%expect_test "what a function declares" =
  print_name_kinds
    {|int f(int n) {
    type Pair = struct { int left; int right; };
    type Color = enum { RED, GREEN };
    constexpr int TWO = 2;
    Pair pair = { .left = n, .right = TWO };
    Color color = GREEN;
    return pair.left + (color == RED);
}
|};
  [%expect
    {|
    int f(int n) {
    //  ^ function declared
    //        ^ parameter declared
        type Pair = struct { int left; int right; };
    //       ^^^^ type declared
    //                           ^^^^ member declared
    //                                     ^^^^^ member declared
        type Color = enum { RED, GREEN };
    //       ^^^^^ type declared
    //                      ^^^ enumerator declared readonly
    //                           ^^^^^ enumerator declared readonly
        constexpr int TWO = 2;
    //                ^^^ constant declared readonly
        Pair pair = { .left = n, .right = TWO };
    //  ^^^^ type
    //       ^^^^ variable declared
    //                 ^^^^ member
    //                        ^ parameter
    //                            ^^^^^ member
    //                                    ^^^ constant readonly
        Color color = GREEN;
    //  ^^^^^ type
    //        ^^^^^ variable declared
    //                ^^^^^ enumerator readonly
        return pair.left + (color == RED);
    //         ^^^^ variable
    //              ^^^^ member
    //                      ^^^^^ variable
    //                               ^^^ enumerator readonly
    }
    |}]

let%expect_test "the names of C headers" =
  print_name_kinds
    {|//- /lib.h closed
#define LIMIT 3
#define NEXT (counter + 1)
typedef struct point { int x; } point_t;
enum mode { FAST, SLOW };
extern int counter;
int norm(point_t p);
//- /main.clm
module c = #include "lib.h";

int f(c::point_t p) { return c::norm(p) + c::LIMIT + c::NEXT + c::counter + c::FAST + p.x; }
|};
  [%expect
    {|
    //- /lib.h closed
    #define LIMIT 3
    #define NEXT (counter + 1)
    typedef struct point { int x; } point_t;
    enum mode { FAST, SLOW };
    extern int counter;
    int norm(point_t p);
    //- /main.clm
    module c = #include "lib.h";
    //     ^ module

    int f(c::point_t p) { return c::norm(p) + c::LIMIT + c::NEXT + c::counter + c::FAST + p.x; }
    //  ^ function declared
    //    ^ module
    //       ^^^^^^^ type
    //               ^ parameter declared
    //                           ^ module
    //                              ^^^^ function
    //                                   ^ parameter
    //                                        ^ module
    //                                           ^^^^^ constant readonly
    //                                                   ^ module
    //                                                      ^^^^ variable
    //                                                             ^ module
    //                                                                ^^^^^^^ variable
    //                                                                          ^ module
    //                                                                             ^^^^ constant readonly
    //                                                                                    ^ parameter
    //                                                                                      ^ member
    |}]

let%expect_test "names that are left out" =
  (* the `inner` of the `using` is a variable and a module, `missing` stands for
     nothing, and `BAD` has no value *)
  print_name_kinds
    {|//- /lib.clm
int inner = 3;

module inner { int depth = 1; }
//- /main.clm
module lib = #include "lib";

using lib::inner;

constexpr int BAD = missing;

int f() { return inner + inner::depth + missing; }
|};
  [%expect
    {|
    //- /lib.clm
    int inner = 3;
    //  ^^^^^ variable declared

    module inner { int depth = 1; }
    //     ^^^^^ module declared
    //                 ^^^^^ variable declared
    //- /main.clm
    module lib = #include "lib";
    //     ^^^ module

    using lib::inner;
    //    ^^^ module

    constexpr int BAD = missing;
    //                  ^^^^^^^ diagnostic: cannot find `missing` in this scope

    int f() { return inner + inner::depth + missing; }
    //  ^ function declared
    //               ^^^^^ variable
    //                       ^^^^^ module
    //                              ^^^^^ variable
    //                                      ^^^^^^^ diagnostic: cannot find `missing` in this scope
    |}]

let%expect_test "what is `const`, abstract or from a system header" =
  (* `p` can change, and what it points to cannot. `own.h` is no system header. *)
  print_name_kinds
    {|//- /own.h closed
int own(int n);
//- /store.clmi
type Handle;
type Same = Handle;
Handle* open_it();
//- /main.clm
module c = #include("<stdlib.h>", "own.h");
module store = #include "store";

type Pair = struct { const int left; int right; };

const int top = 1;

int f(const int n, const int* p, int* const q, store::Handle* h, store::Same* s) {
    const int twice = n * 2;
    Pair pair = { 1, 2 };
    return c::abs(n) + c::own(*p) + c::EXIT_FAILURE + twice + *q + pair.left + pair.right + top;
}
|};
  [%expect
    {|
    //- /own.h closed
    int own(int n);
    //- /store.clmi
    type Handle;
    //   ^^^^^^ type declared abstract
    type Same = Handle;
    //   ^^^^ type declared
    //          ^^^^^^ type abstract
    Handle* open_it();
    ^^^^^^ // type abstract
    //      ^^^^^^^ function declared
    //- /main.clm
    module c = #include("<stdlib.h>", "own.h");
    //     ^ module
    module store = #include "store";
    //     ^^^^^ module

    type Pair = struct { const int left; int right; };
    //   ^^^^ type declared
    //                             ^^^^ member declared readonly
    //                                       ^^^^^ member declared

    const int top = 1;
    //        ^^^ variable declared readonly

    int f(const int n, const int* p, int* const q, store::Handle* h, store::Same* s) {
    //  ^ function declared
    //              ^ parameter declared readonly
    //                            ^ parameter declared
    //                                          ^ parameter declared readonly
    //                                             ^^^^^ module
    //                                                    ^^^^^^ type abstract
    //                                                            ^ parameter declared
    //                                                               ^^^^^ module
    //                                                                      ^^^^ type
    //                                                                            ^ parameter declared
        const int twice = n * 2;
    //            ^^^^^ variable declared readonly
    //                    ^ parameter readonly
        Pair pair = { 1, 2 };
    //  ^^^^ type
    //       ^^^^ variable declared
        return c::abs(n) + c::own(*p) + c::EXIT_FAILURE + twice + *q + pair.left + pair.right + top;
    //         ^ module
    //            ^^^ function system
    //                ^ parameter readonly
    //                     ^ module
    //                        ^^^ function
    //                             ^ parameter
    //                                  ^ module
    //                                     ^^^^^^^^^^^^ constant system readonly
    //                                                    ^^^^^ variable readonly
    //                                                             ^ parameter readonly
    //                                                                 ^^^^ variable
    //                                                                      ^^^^ member readonly
    //                                                                             ^^^^ variable
    //                                                                                  ^^^^^ member
    //                                                                                          ^^^ variable readonly
    }
    |}]
