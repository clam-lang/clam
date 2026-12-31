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
let show c =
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
    C_warnings.diagnostics configuration ~root:Path.here ~header source_map
      ~core:no_core c
  with
  | by_file ->
      Path.Map.find_opt file by_file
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
