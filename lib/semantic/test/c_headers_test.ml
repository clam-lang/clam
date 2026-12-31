open Places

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
