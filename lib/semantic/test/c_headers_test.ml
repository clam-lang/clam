open Fixture_queries

let%expect_test "hover on what a C header declares" =
  check [ Hover ]
    {|module c = #include "<stdlib.h>";
int main() { return c::abs(c::EXIT_FAILURE); }
//                     ^^^ abs
//                            ^^^^^^^^^^^^ EXIT_FAILURE
|};
  [%expect
    {|
    abs: int abs(int)
    EXIT_FAILURE: int EXIT_FAILURE = 1
    |}]

let%expect_test "hover on a type whose body a C header does not give" =
  check [ Hover ]
    {|//- /main.clm
module h = #include "handle.h";

int is_open(h::handle_t* handle, h::word_t* word, h::known_t* known) {
//             ^^^^^^^^ handle_t
//                                  ^^^^^^ word_t
//                                                   ^^^^^^^ known_t
    return known.fd;
}
//- /handle.h closed
typedef struct handle handle_t;
typedef union word word_t;
typedef struct { int fd; } known_t;
|};
  [%expect
    {|
    handle_t: type handle_t = struct handle;
    word_t: type word_t = union word;
    known_t: type known_t = struct {
        int fd;
    };
    |}]

let%expect_test "definition in a C header" =
  check
    [ Declaration; Definition ]
    {|//- /main.clm
module c = #include("shape.h", "other.h");
//     ^ c
c::Size size;
// ^^^^ Size
//      ^^^^ error: module-level variable without an initializer
int f(struct c::point* p) {
//              ^^^^^ point
    return c::area(p) + c::LIMIT + c::TOTAL + c::COUNT + c::GREEN + c::made();
//         ^ c
//            ^^^^ area
//                         ^^^^^ LIMIT
//                                    ^^^^^ TOTAL
//                                               ^^^^^ COUNT
//                                                          ^^^^^ GREEN
//                                                                     ^^^^ made
}
int main() { return c::twice(c::other()); }
//                     ^^^^^ twice
//                              ^^^^^ other
//- /user.clmi
module s = #include "shape.h";
//     ^ s
int g(struct s::point* p);
//              ^^^^^ point
//- /shape.h closed
#include "size.h"
| // decl:c decl:s def:c def:s
#define LIMIT 10
//      | decl:LIMIT def:LIMIT
#define TOTAL (count + 1)
//      | decl:TOTAL def:TOTAL
#define COUNT count
#define DECLARE(name) int name(void)
struct point;
//     | decl:point
int area(struct point* p);
//  | decl:area def:area
struct point { int x; };
//     | def:point
enum { RED, GREEN };
//          | decl:GREEN def:GREEN
extern int count;
//         | decl:COUNT def:COUNT
DECLARE(made);
| // decl:made def:made
static int twice(int n);
//         | decl:twice
static int twice(int n) { return 2 * n; }
//         | def:twice
//- /size.h closed
typedef struct { int w; } Size;
//                        | decl:Size def:Size
//- /other.h closed
int other(void);
| // decl:c def:c
//  | decl:other def:other
|};
  [%expect {| |}]
