let no_core : Core.t =
  {
    file = Path.of_string "main.clm";
    adts = Symbol.Body_id.Map.empty;
    declared = Symbol.Body_id.Map.empty;
    imports = [];
    headers = [];
    variables = [];
    functions = [];
  }

(* Lines 3 and 5 of the C are of one part of the source, and line 4 of
   another. *)
let show ?(without_text = C_warnings.Raises) c =
  let file = Path.of_string "main.clm" in
  let place start stop : Source_map.place =
    {
      file;
      span =
        Source.Span.make
          (Source.Offset.of_int start)
          (Source.Offset.of_int stop);
    }
  in
  let source_map =
    Source_map.(
      empty
      |> add ~line:3 (place 20 30)
      |> add ~line:4 (place 10 15)
      |> add ~line:5 (place 20 30))
  in
  let configuration : C_headers.configuration =
    { include_paths = []; system_paths = []; defines = [] }
  in
  let header = "int printf(const char*, ...);" in
  match
    C_warnings.in_c configuration ~root:Path.here ~header ~without_text
      source_map ~core:no_core c
  with
  | { diagnostics; lines_with_noescape } ->
      List.iter (Format.printf "a `noescape` in line %d@.") lines_with_noescape;
      Path.Map.find_opt file diagnostics
      |> Option.value ~default:[]
      |> List.iter (fun (d : Source.Diagnostic.t) ->
          print_endline (Source.Diagnostic.to_string d);
          List.iter (Format.printf "  %a@." Source.Diagnostic.pp_note) d.notes)
  | exception Failure reason -> print_endline reason

let%expect_test "what is said twice about one part of the source" =
  show
    {|#include "clam.h"
void f(int a) {
    printf("%s", a);
    a = a == a;
    printf("%s", a);
}|};
  [%expect
    {|
    warning 10..15: comparison always has the same result
    warning 20..30: suspicious format string
      note: clang says: format specifies type 'char *' but the argument has type 'int'
    |}]

let%expect_test "two things about one part of the source" =
  show {|#include "clam.h"

void f(int a) { printf("%s", a, a); }|};
  [%expect
    {|
    warning 20..30: suspicious format string
      note: clang says: format specifies type 'char *' but the argument has type 'int'
      note: clang says: data argument not used by format string
    |}]

let%expect_test "what is not about the program" =
  show {|int f(int a) { return a == a; }|};
  [%expect
    {| clang warns about line 1 of the generated C: self-comparison always evaluates to true [-Wtautological-compare] |}];
  show {|int f(int a) { return b; }|};
  [%expect
    {| clang cannot read line 1 of the generated C: use of undeclared identifier 'b' |}]

let%expect_test "a pointer to a function of another type" =
  show ~without_text:Is_shown
    {|typedef void visit(__attribute__((noescape)) int *at);
void add(int *at);
visit *right = add;
visit *both[2] = { add, add };|};
  [%expect
    {|
    a `noescape` in line 3
    a `noescape` in line 4
    a `noescape` in line 4
    |}];
  show ~without_text:Is_shown
    {|void wrong(long *at);
void (*f)(int *) = wrong;|};
  [%expect
    {| clang warns about line 2 of the generated C: incompatible function pointer types initializing 'void (*)(int *)' with an expression of type 'void (long *)' [-Wincompatible-function-pointer-types] |}]

(* The pragma turns a warning on that [C_warnings] does not ask for, so it has no
   text for it. A new clang can have such a one in a group that is on. *)
let%expect_test "a warning without a text" =
  let on_line_3 =
    {|#pragma clang diagnostic warning "-Wunused-variable"
void f(void) {
    int n;
}|}
  in
  show on_line_3 ~without_text:Is_shown;
  [%expect
    {|
    warning 20..30: clang warns about the C that this is compiled to
      note: clang says: unused variable 'n'
      note: clam has no text of its own for `-Wunused-variable` yet: please report this
    |}];
  show on_line_3 ~without_text:Raises;
  [%expect
    {| clang warns about line 3 of the generated C: unused variable 'n' [-Wunused-variable] |}];
  show ~without_text:Is_shown
    {|#pragma clang diagnostic warning "-Wunused-variable"
void f(void) { int n; }|};
  [%expect
    {| clang warns about line 2 of the generated C: unused variable 'n' [-Wunused-variable] |}]
