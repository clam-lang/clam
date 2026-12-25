let show text =
  let args = [ "-xc"; "-std=c23"; "-nostdinc" ] in
  let unit_ =
    Option.get (Clang.parse ~args ~path:(Path.of_string "test.c") text)
  in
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
