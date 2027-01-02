let with_unit text (read : 'unit. 'unit Clang.unit_ -> 'a) =
  let args = [ "-xc"; "-std=c23"; "-nostdinc" ] in
  Clang.with_unit ~macros:Listed ~args ~path:(Path.of_string "test.c") text read
  |> Option.get

let show text =
  with_unit text @@ fun unit_ ->
  Clang.errors unit_
  |> List.iter (fun ({ message; place } : Clang.error) ->
      Printf.printf "%d: %s\n" place.line message);
  Clang.declarations unit_
  |> List.iter (fun cursor ->
      let { Clang.file; line; _ } = Clang.place cursor in
      if Option.is_some file then
        Printf.printf "%d %s: %s\n" line (Clang.name cursor)
          (Clang.text (Clang.type_ cursor)))

(* A callback is given each cursor by value. *)
let%expect_test "declarations" =
  show
    {|int f(const char* s, ...);
typedef struct { int a; } S;
S* _Nonnull g(void);
int x = 1;|};
  [%expect
    {|
    1 f: int (const char *, ...)
    2 S: S
    2 S: S
    3 g: S * _Nonnull (void)
    4 x: int
    |}]

let%expect_test "an error is where the macro is used" =
  show {|#define M static

int x = (M);|};
  [%expect {|
    3: expected expression
    1 M:
    3 M:
    3 x: int
    |}]

let%expect_test "the source of a declaration has no macros" =
  let text =
    {|#define SIZE 7
enum { ROOMS = SIZE };
static int area = SIZE;
static int room(void) { struct { int a; } s = { SIZE }; return s.a + ROOMS; }|}
  in
  with_unit text @@ fun unit_ ->
  Clang.declarations unit_
  |> List.filter (fun cursor -> Option.is_some (Clang.place cursor).file)
  |> List.filter (fun cursor -> Clang.kind cursor <> Clang.Macro)
  |> List.iter (fun cursor -> print_endline (Clang.source cursor));
  [%expect
    {|
    enum {
        ROOMS = 7
    }
    static int area = 7
    static int room(void) {
        struct {
            int a;
        } s = {7};
        return s.a + ROOMS;
    }
    |}]

(* Each `f` has the attribute in another place of its type. *)
let%expect_test "the attribute that a function type has of its own" =
  let text =
    {|typedef void takes(int, void (*)(int));
typedef void takes_leaving(int, void (*)(int) __attribute__((noreturn)));
typedef void (*returns(int))(int);
typedef void (*returns_leaving(int))(int) __attribute__((noreturn));
typedef void leaves(int) __attribute__((noreturn));
typedef void leaves_and_takes(void (*)(int)) __attribute__((noreturn));
typedef void leaves_and_takes_leaving(leaves *) __attribute__((noreturn));
typedef leaves *returns_leaving_too(leaves *);
typedef int other(int) __attribute__((preserve_most));
typedef int other_takes(int (*)(int)) __attribute__((preserve_most));
typedef int takes_other(other *);
typedef int (*returns_other(int))(int) __attribute__((preserve_most));
typedef other *returns_other_too(int);
typedef int plain();
typedef void borrows(__attribute__((noescape)) int *);
typedef void borrows_second(int, __attribute__((noescape)) int *);
typedef void borrows_and_leaves(__attribute__((noescape)) int *) __attribute__((noreturn));
typedef void takes_borrowing(borrows *);|}
  in
  with_unit text @@ fun unit_ ->
  Clang.declarations unit_
  |> List.filter (fun cursor -> Clang.kind cursor = Clang.Typedef)
  |> List.filter (fun cursor -> Option.is_some (Clang.place cursor).file)
  |> List.iter (fun cursor ->
      let attribute =
        match Clang.function_attribute (Clang.underlying cursor) with
        | Some Never_returns -> "never returns"
        | Some Called_differently -> "called differently"
        | None -> "none"
      in
      Printf.printf "%s: %s\n" (Clang.name cursor) attribute);
  [%expect
    {|
    takes: none
    takes_leaving: none
    returns: none
    returns_leaving: never returns
    leaves: never returns
    leaves_and_takes: never returns
    leaves_and_takes_leaving: never returns
    returns_leaving_too: none
    other: called differently
    other_takes: called differently
    takes_other: none
    returns_other: called differently
    returns_other_too: none
    plain: none
    borrows: none
    borrows_second: none
    borrows_and_leaves: never returns
    takes_borrowing: none
    |}]

let%expect_test "the head of a function that does not return" =
  let text =
    {|
[[noreturn]] void a(void);
_Noreturn void b(void);
extern _Noreturn void c(int x);
__attribute__((deprecated("_Noreturn"))) void d(void);
[[deprecated("noreturn]]")]] void e(void);
__attribute__((cold)) _Noreturn void f(void);
static _Noreturn inline void g(void) { for (;;) {} }
[[_Noreturn]] void h(void);
[[noreturn, deprecated]] void i(void);
void j(void (*p)(void) __attribute__((noreturn)));
[[gnu::noreturn]] void k(void);
[[deprecated]] _Noreturn void l(void);
[[deprecated]] __attribute__((cold)) _Noreturn void m(void);
[[gnu::cold]] extern _Noreturn void n(void);
|}
  in
  with_unit text @@ fun unit_ ->
  Clang.declarations unit_
  |> List.filter (fun cursor -> Option.is_some (Clang.place cursor).file)
  |> List.iter (fun cursor -> print_endline (Clang.head cursor));
  [%expect
    {|
    [[noreturn]] void a(void)
    _Noreturn void b(void)
    _Noreturn extern void c(int x)
    __attribute__((deprecated("_Noreturn"))) void d(void)
    [[deprecated("noreturn]]")]] void e(void)
    _Noreturn __attribute__((cold)) void f(void)
    _Noreturn static inline void g(void)
    [[_Noreturn]] void h(void)
    [[noreturn]] [[deprecated("")]] void i(void)
    void j(void (*p)(void) __attribute__((noreturn)))
    void k(void)
    _Noreturn [[deprecated("")]] void l(void)
    _Noreturn [[deprecated("")]] __attribute__((cold)) void m(void)
    _Noreturn [[gnu::cold]] extern void n(void)
    |}]
