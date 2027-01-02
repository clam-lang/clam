(* A tab is shown as <TAB>, so that the expected output shows it. *)
let format_with options source =
  match Formatter.format options source with
  | Formatted formatted ->
      String.split_on_char '\t' formatted
      |> String.concat "<TAB>" |> print_string
  | Turned_off -> print_endline "turned off"
  | Wrong_comment errors | Invalid errors ->
      errors
      |> List.iter (fun e -> print_endline (Source.Diagnostic.to_string e))

let format = format_with Formatter.Options.default

let format_twice source =
  format source;
  match Formatter.format Formatter.Options.default source with
  | Formatted formatted -> format formatted
  | Turned_off | Wrong_comment _ | Invalid _ -> ()

let%expect_test "the lines of the source do not matter" =
  format {|int main(){int x=1;


  int y
=2; return x+y;}|};
  [%expect
    {|
    int main() {
        int x = 1;

        int y = 2;
        return x + y;
    }
    |}]

let%expect_test "a call is on one line or has a line for each argument" =
  format
    {|void f() { print(c"%s\n", name); print(c"error: %s in the file %s\n", message_of(error), name_of(file)); }|};
  [%expect
    {|
    void f() {
        print(c"%s\n", name);
        print(c"error: %s in the file %s\n", message_of(error), name_of(file));
    }
    |}]

let%expect_test "a comma at the end gives each item a line" =
  format
    {|int[2] a = { 1, 2 };
int[2] b = { 1, 2, };
P p = { .x = 1, .y = { 1, }, };
type E = enum { A, B, };|};
  [%expect
    {|
    int[2] a = { 1, 2 };
    int[2] b = {
        1,
        2,
    };
    P p = {
        .x = 1,
        .y = {
            1,
        },
    };
    type E = enum {
        A,
        B,
    };
    |}]

let%expect_test "a chain of operators is broken at each or at none" =
  format
    {|void f() { x = a + b - c * d; x = first_operand_name * second_operand_name + third_operand_name - fourth_operand; x = first_operand_name ?? second_operand_name ?? third_operand_name ?? fourth_name; }|};
  [%expect
    {|
    void f() {
        x = a + b - c * d;
        x = first_operand_name * second_operand_name
            + third_operand_name
            - fourth_operand;
        x = first_operand_name
            ?? second_operand_name
            ?? third_operand_name
            ?? fourth_name;
    }
    |}]

let%expect_test "a condition that is too long" =
  format
    {|void f() { if (first_condition_is_long && second_condition_is_long || third_condition_is_long) return; while (first_condition_is_long && second_condition_is_long_too) step_to_next(); }|};
  [%expect
    {|
    void f() {
        if (
            first_condition_is_long && second_condition_is_long
            || third_condition_is_long
        )
            return;
        while (first_condition_is_long && second_condition_is_long_too)
            step_to_next();
    }
    |}]

let%expect_test "a conditional expression" =
  format
    {|int f() { return a ? b : c; }
int g() { return is_there_something_to_do ? do_the_thing_that_is_to_be_done() : zero_or_less(); }|};
  [%expect
    {|
    int f() { return a ? b : c; }
    int g() {
        return is_there_something_to_do
            ? do_the_thing_that_is_to_be_done()
            : zero_or_less();
    }
    |}]

let%expect_test "if, with and without else" =
  format
    {|void f() { if (a) return; if (a) { return; } if (a) x = 1; else x = 2; if (a) { g(); } else if (b) { h(); } else i(); if (a) if (b) return; }|};
  [%expect
    {|
    void f() {
        if (a) return;
        if (a) {
            return;
        }
        if (a)
            x = 1;
        else
            x = 2;
        if (a) {
            g();
        } else if (b) {
            h();
        } else
            i();
        if (a)
            if (b) return;
    }
    |}]

let%expect_test "loops" =
  format
    {|void f() { for (int i = 0; i < 3; i++) g(i); for (;;) {} while (a) { g(); } while (a) ; do { g(); } while (a); do g(); while (a); outer: loop { break outer; } }|};
  [%expect
    {|
    void f() {
        for (int i = 0; i < 3; i++) g(i);
        for (;;) {}
        while (a) {
            g();
        }
        while (a) ;
        do {
            g();
        } while (a);
        do
            g();
        while (a);
        outer: loop {
            break outer;
        }
    }
    |}]

let%expect_test "switch" =
  format
    {|int f() { switch (a) { case 1: case 2: return 1; case 3: g(); break; case .word( *w): { h(); } case 4: case 5: default: g(); } }|};
  [%expect
    {|
    int f() {
        switch (a) {
            case 1: case 2: return 1;
            case 3:
                g();
                break;
            case .word(*w): {
                h();
            }
            case 4: case 5: default: g();
        }
    }
    |}]

let%expect_test "functions" =
  format
    {|int one() { return 1; }
void nothing() { }
void two() { a(); b(); }
void block() { { } }
int sum(int the_first_parameter, int the_second_parameter, int the_third_parameter) { return 0; }
T id<T>(T x) { return x; }|};
  [%expect
    {|
    int one() { return 1; }
    void nothing() {}
    void two() {
        a();
        b();
    }
    void block() {
        {}
    }
    int sum(
        int the_first_parameter,
        int the_second_parameter,
        int the_third_parameter
    ) {
        return 0;
    }
    T id<T>(T x) { return x; }
    |}]

let%expect_test "types" =
  format
    {|type P = struct { int x, y; };
type T = enum union { int a; void b; };
type F = int(int, char* c)*?;
type A = Map<Vec<int>>[4]; const int* const p; int[*] q;
type B = struct { unsigned a:3; int:0; };|};
  [%expect
    {|
    type P = struct { int x, y; };
    type T = enum union {
        int a;
        void b;
    };
    type F = int(int, char* c)*?;
    type A = Map<Vec<int>>[4];
    const int* const p;
    int[*] q;
    type B = struct { unsigned a : 3; int : 0; };
    |}]

let%expect_test "modules" =
  format
    {|module type S { type T; }
module type R { type T; T f(T x); }
module m:S<T=int>{ type T = int; }
module f(p:S):S;
module g = f(m);
module os = switch (1) { case 1: #include "a"; default: #include "b"; };
using module m; using m::{ A,B };|};
  [%expect
    {|
    module type S { type T; }
    module type R {
        type T;
        T f(T x);
    }
    module m : S<T = int> {
        type T = int;
    }
    module f(p : S) : S;
    module g = f(m);
    module os = switch (1) {
        case 1: #include "a";
        default: #include "b";
    };
    using module m;
    using m::{A, B};
    |}]

let%expect_test "signs that would become another keep their space" =
  format
    {|void f() { x = - -y; x = -(-y); x = & *p; x >>= 1; x = y >> 1; x = sizeof x + sizeof (int); }|};
  [%expect
    {|
    void f() {
        x = - -y;
        x = -(-y);
        x = &*p;
        x >>= 1;
        x = y >> 1;
        x = sizeof x + sizeof(int);
    }
    |}]

let%expect_test "one empty line is kept" =
  format {|

int a;
int b;



int c;
void f() {

    a();

    b();

}

|};
  [%expect
    {|
    int a;
    int b;

    int c;
    void f() {
        a();

        b();
    }
    |}]

let%expect_test "comments" =
  format
    {|// The first.   

// Of a.
int a; // after a
/* in */ int b;
void f(int x, // first
  int y /* second */) {
  // Before if.
  if (x) return; // done
  g(/* none */);
  // last
}
void h() { // why
}
// end|};
  [%expect
    {|
    // The first.

    // Of a.
    int a; // after a
    /* in */ int b;
    void f(
        int x, // first
        int y /* second */
    ) {
        // Before if.
        if (x) return; // done
        g(/* none */);
        // last
    }
    void h() { // why
    }
    // end
    |}]

let%expect_test "a comment after an else, and in a chain" =
  format
    {|void f() {
  if (a) { g(); }
  // otherwise
  else { h(); }
  x = a // one
    + b;
}|};
  [%expect
    {|
    void f() {
        if (a) {
            g();
        }
        // otherwise
        else {
            h();
        }
        x = a // one
            + b;
    }
    |}]

let%expect_test "a comment before the first operand in parentheses" =
  format_twice {|int x = (/* in */ 5 ^ (
// own
3));|};
  [%expect
    {|
    int x = (
        /* in */ 5
        ^ (
            // own
            3
        )
    );
    int x = (
        /* in */ 5
        ^ (
            // own
            3
        )
    );
    |}]

let%expect_test "a comment of several lines does not break what it follows" =
  format_twice {|void f(int n) { if (n) return; /* a
 b */ }|};
  [%expect
    {|
    void f(int n) {
        if (n) return; /* a
     b */
    }
    void f(int n) {
        if (n) return; /* a
     b */
    }
    |}]

let%expect_test "a file that is turned off" =
  format {|// clam-fmt: off
int  x;|};
  format
    {|// About the file.
/* clam-fmt: off, as this is tested here */ int = ;|};
  [%expect {|
    turned off
    turned off
    |}]

let%expect_test "a comment for clam-fmt that does nothing" =
  format {|// clam-fmt: of
int  x;|};
  format {|// clam-fmt: offset
int  x;|};
  format {|int  x;
// clam-fmt: off|};
  [%expect
    {|
    error 0..15: unknown `clam-fmt` comment
    error 0..19: unknown `clam-fmt` comment
    error 8..24: `clam-fmt: off` after the start of the file
    |}]

let%expect_test "a comment that names clam-fmt" =
  format {|// clam-fmt formats this.
int  x;|};
  [%expect {|
    // clam-fmt formats this.
    int x;
    |}]

let%expect_test "a backslash at the end of the file does not join a line" =
  format {|int x; // c \|};
  [%expect {| int x; // c \ |}]

let%expect_test "attributes" =
  format
    {|[[nodiscard,  a::b(c,  d)]] int f();
void g() { switch (x) { case 1: h(); [[fallthrough]]; default: } }
[[a]] [[b]] #check(1); [[a]] static_assert(1);
void h() { [[a]] { g(); } [[a]] if (x) return; }
int i(int n)[[unsequenced]] { return n; }
int(int)  [[unsequenced]]* j = i;|};
  [%expect
    {|
    [[nodiscard, a::b(c, d)]] int f();
    void g() {
        switch (x) {
            case 1:
                h();
                [[fallthrough]];
            default:
        }
    }
    [[a]] [[b]] #check(1);
    [[a]] static_assert(1);
    void h() {
        [[a]] {
            g();
        }
        [[a]] if (x) return;
    }
    int i(int n) [[unsequenced]] { return n; }
    int(int)[[unsequenced]]* j = i;
    |}]

let%expect_test "an error is given back" =
  format {|int main() { return 1 }|};
  [%expect {| error 22..23: expected `;`, found `}` |}]

let%expect_test "an empty file" =
  format {|

|};
  [%expect]

let%expect_test "a file of comments" =
  format {|
// one


// two|};
  [%expect {|
    // one

    // two
    |}]

let call_in_a_loop =
  {|void f(int n) { for (int i = 0; i < n; i++) { print(c"%d of %d\n", i, n); } }|}

let%expect_test "the width and the indentation are options" =
  let options : Formatter.Options.t =
    { width = Columns 34; indentation = Spaces 2 }
  in
  format_with options call_in_a_loop;
  format_with { options with indentation = Spaces 4 } call_in_a_loop;
  [%expect
    {|
    void f(int n) {
      for (int i = 0; i < n; i++) {
        print(c"%d of %d\n", i, n);
      }
    }
    void f(int n) {
        for (int i = 0; i < n; i++) {
            print(
                c"%d of %d\n",
                i,
                n
            );
        }
    }
    |}]

let%expect_test "a level can be a tab, which counts as its width" =
  let options : Formatter.Options.t =
    { width = Columns 40; indentation = Tabs 4 }
  in
  format_with options call_in_a_loop;
  format_with { options with indentation = Tabs 8 } call_in_a_loop;
  [%expect
    {|
    void f(int n) {
    <TAB>for (int i = 0; i < n; i++) {
    <TAB><TAB>print(c"%d of %d\n", i, n);
    <TAB>}
    }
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

let%expect_test "with no limit, a long call stays on one line" =
  let options : Formatter.Options.t =
    { width = Unbounded; indentation = Spaces 4 }
  in
  format_with options
    {|void f() { print(c"error: %s in the file %s at the line %d, column %d\n", message_of(error), name_of(file), line, column); exit(1); }|};
  [%expect
    {|
    void f() {
        print(c"error: %s in the file %s at the line %d, column %d\n", message_of(error), name_of(file), line, column);
        exit(1);
    }
    |}]

(* [from_editorconfig text fallback] shows the options that an `.editorconfig`
   of [text] gives for a file beside it, over [fallback]. *)
let from_editorconfig text (fallback : Formatter.Options.t) =
  let directory = Path.of_string "/project" in
  let editorconfig =
    Editorconfig.properties
      [ Editorconfig.parse ~directory text ]
      (Path.( / ) directory "main.clm")
  in
  let { width; indentation } : Formatter.Options.t =
    Formatter.Options.with_editorconfig editorconfig fallback
  in
  Format.printf "%s, %s@."
    (match width with
    | Columns n -> Format.sprintf "%d columns" n
    | Unbounded -> "unbounded")
    (match indentation with
    | Spaces n -> Format.sprintf "%d spaces" n
    | Tabs n -> Format.sprintf "tabs of %d" n)

let spaces : Formatter.Options.t =
  { width = Columns 80; indentation = Spaces 3 }

let tabs : Formatter.Options.t = { width = Columns 80; indentation = Tabs 5 }

let%expect_test "an .editorconfig that says nothing keeps the fallback" =
  from_editorconfig "" spaces;
  from_editorconfig {|[*.h]
indent_size = 2
max_line_length = 40|} tabs;
  [%expect {|
    80 columns, 3 spaces
    80 columns, tabs of 5
    |}]

let%expect_test "indent_style = tab gives tabs of the tab_width" =
  from_editorconfig {|[*]
indent_style = tab
tab_width = 2|} spaces;
  from_editorconfig {|[*]
indent_style = tab
indent_size = 6|} spaces;
  from_editorconfig {|[*]
indent_style = tab|} spaces;
  [%expect
    {|
    80 columns, tabs of 2
    80 columns, tabs of 6
    80 columns, tabs of 3
    |}]

let%expect_test "indent_style = space gives spaces of the indent_size" =
  from_editorconfig {|[*]
indent_style = space
indent_size = 2|} tabs;
  from_editorconfig {|[*]
indent_style = space
tab_width = 7|} tabs;
  [%expect {|
    80 columns, 2 spaces
    80 columns, 5 spaces
    |}]

let%expect_test "with no indent_style, the columns change but not the style" =
  from_editorconfig {|[*]
indent_size = 2|} spaces;
  from_editorconfig {|[*]
indent_size = 2|} tabs;
  from_editorconfig {|[*]
tab_width = 7|} spaces;
  from_editorconfig {|[*]
tab_width = 7|} tabs;
  [%expect
    {|
    80 columns, 2 spaces
    80 columns, tabs of 2
    80 columns, 3 spaces
    80 columns, tabs of 7
    |}]

let%expect_test "max_line_length gives the width" =
  from_editorconfig {|[*]
max_line_length = 40|} spaces;
  from_editorconfig {|[*]
max_line_length = off|} spaces;
  [%expect {|
    40 columns, 3 spaces
    unbounded, 3 spaces
    |}]
