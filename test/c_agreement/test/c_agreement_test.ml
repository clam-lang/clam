(* Changes the C of `main` in one place at a time. The other tests trust that
   [C_agreement] finds each difference that matters. *)

let lib =
  {|typedef long clam_aligned32_long __attribute__((aligned(32)));
struct clam_array2_to_long { long* clam_0[2]; };
struct clam_slice_to_long { long** clam_0; unsigned long clam_1; };
struct clam_lib_Holder { long* clam_0; int (*clam_1)(long*); struct clam_array2_to_long clam_2; };
long* clam_lib_shared = (&clam_lib_kept);
CLAM_NOESCAPE_BEGIN int (*clam_lib_chosen)(long*) = ((void*)0); CLAM_NOESCAPE_END
struct clam_array2_to_long clam_lib_pair = {{(&clam_lib_kept), (&clam_lib_kept)}};
long* clam_lib_get()
int clam_lib_read(long* clam_0_p)
int clam_lib_call(int (*clam_1_reader)(long*), long* clam_2_p)
int (*clam_lib_reader())(long*)
clam_aligned32_long clam_lib_total = 0L;
clam_aligned32_long* clam_lib_wide(clam_aligned32_long* clam_3_p)
|}

let main =
  {|typedef long clam_aligned32_long __attribute__((aligned(32)));
struct clam_array2_to_long { long* clam_0[2]; };
struct clam_slice_to_long { long** clam_0; unsigned long clam_1; };
struct clam_lib_Holder { long* clam_0; int (*clam_1)(long*); struct clam_array2_to_long clam_2; };
extern long* clam_lib_shared;
extern int (*clam_lib_chosen)(long*);
extern struct clam_array2_to_long clam_lib_pair;
extern long* clam_lib_get();
extern int clam_lib_read(long*);
extern int clam_lib_call(int (*)(long*), long*);
extern int (*clam_lib_reader())(long*);
extern clam_aligned32_long* clam_lib_wide(clam_aligned32_long*);
extern clam_aligned32_long clam_lib_total;
|}

(* What is changed, in the line that has [in_], from [from] to [into]. *)
let changes =
  [
    ("nothing", "clam_lib_read", "", "");
    ("type of an element", "array2_to_long {", "long*", "int*");
    ("type of a member", "Holder {", "(long*)", "(int*)");
    ("number of members", "Holder {", " struct clam_array2_to_long clam_2;", "");
    ( "order of members",
      "slice_to_long {",
      "long** clam_0; unsigned long clam_1;",
      "unsigned long clam_0; long** clam_1;" );
    ("result", "clam_lib_get", "long*", "int*");
    ("parameter", "clam_lib_read", "long*", "int*");
    ("`const` behind a parameter", "clam_lib_read", "long*", "const long*");
    ("number of parameters", "clam_lib_call", ", long*", "");
    ("`...`", "clam_lib_read", "long*", "long*, ...");
    ("callback", "clam_lib_call", "(*)(long*)", "(*)(int*)");
    ("function that is given back", "clam_lib_reader", "(long*)", "(int*)");
    ("variable", "clam_lib_shared", "long*", "int*");
    ("`const` variable", "clam_lib_shared", "long*", "long* const");
    ("variable with a function", "clam_lib_chosen", "(long*)", "(int*)");
    ("variable with a struct", "clam_lib_pair", "array2", "array3");
    ("alignment of a type", "typedef", "aligned(32)", "aligned(16)");
    ("alignment of a variable", "clam_lib_total", "clam_aligned32_long", "long");
    ( "alignment behind a result",
      "clam_lib_wide",
      "clam_aligned32_long*",
      "long*" );
  ]

let replace_first text ~from ~into =
  let length = String.length from in
  let rec at i =
    if i + length > String.length text then failwith "nothing to change"
    else if String.equal (String.slice text ~start:i ~stop:(i + length)) from
    then
      String.take i text ^ into
      ^ String.slice text ~start:(i + length) ~stop:(String.length text)
    else at (i + 1)
  in
  at 0

let has text part =
  match replace_first text ~from:part ~into:"" with
  | _ -> true
  | exception Failure _ -> false

let%expect_test "each difference is found" =
  let changed ~in_ ~from ~into =
    let found = ref false in
    let change line =
      if (not !found) && has line in_ then begin
        found := true;
        replace_first line ~from ~into
      end
      else line
    in
    let text =
      String.split_on_char '\n' main |> List.map change |> String.concat "\n"
    in
    if !found then text else failwith "no such line"
  in
  List.iter
    (fun (name, in_, from, into) ->
      let found = C_agreement.disagreements [ lib; changed ~in_ ~from ~into ] in
      (* Counted once, to be printed. *)
      Format.printf "%s: %d@." name
        ((List.length [@alert "-slow_search"]) found))
    changes;
  [%expect
    {|
    nothing: 0
    type of an element: 2
    type of a member: 2
    number of members: 2
    order of members: 2
    result: 2
    parameter: 2
    `const` behind a parameter: 2
    number of parameters: 2
    `...`: 2
    callback: 2
    function that is given back: 2
    variable: 2
    `const` variable: 2
    variable with a function: 2
    variable with a struct: 2
    alignment of a type: 2
    alignment of a variable: 2
    alignment behind a result: 0
    |}]
