open Core_eval

let rec pp_value ppf = function
  | Integer { value; _ } -> Z.pp_print ppf value
  | Floating { value; _ } -> Floating.pp_value ppf value
  | Bool b -> Format.pp_print_bool ppf b
  | Null -> Format.pp_print_string ppf "null"
  | Function _ -> Format.pp_print_string ppf "a function"
  | Pointer { target; path; _ } ->
      let target =
        match target with
        | Local _ -> "a local"
        | Text _ -> "a string literal"
        | Nowhere -> "nothing"
      in
      (* Counted once, to be printed. *)
      Format.fprintf ppf "a pointer into %s, %d steps in" target
        ((List.length [@alert "-slow_search"]) path)
  | Alignment _ -> Format.pp_print_string ppf "alignof"
  | Parts { set; rest } ->
      Format.fprintf ppf "{%a, the rest %s}"
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
           (fun ppf (i, value) -> Format.fprintf ppf "%d: %a" i pp_value value))
        (Parts.bindings set) (fill rest)
  | Union { member; value } ->
      Format.fprintf ppf "union .%d = %a" member pp_value value
  | Case { case; payload } ->
      Format.fprintf ppf "case .%d(%a)" case pp_value payload
  | Filled f -> Format.pp_print_string ppf (fill f)

and fill = function Zero -> "zero" | Unset -> "unset"

let problem = function
  | Undefined undefined -> (
      match undefined with
      | Overflow -> "overflow"
      | Division_by_zero -> "division by zero"
      | Out_of_bounds -> "out of bounds"
      | Null_pointer -> "null pointer"
      | Not_a_number | Shift_count | Shift_of_negative | Does_not_fit
      | No_enumerator | Outside _ ->
          "another check")
  | Freed -> "freed"
  | Reinterpreted -> "reinterpreted"
  | Called_as_another_type -> "called as another type"
  | Inactive_member -> "inactive member"
  | Volatile -> "volatile"
  | Writes_text -> "writes text"
  | Writes_const -> "writes const"
  | Not_constant -> "not constant"
  | Compares_functions -> "compares functions"

(* Runs the function [name] of [src] with [args], with the others for the calls
   in it. *)
let run ?(steps = 10000) ?(depth = 64) src name args =
  let { Front_end.interface; typed } = Front_end.check src in
  let file = Path.of_string "main.clm" in
  let lines = Source.Lines.of_text src in
  let symbols = Front_end.symbols typed in
  let find_body id = Symbol.Body_id.Map.find_opt id typed.structs in
  let bodies =
    bodies (fun id -> Option.get (find_body id) |> Lower.body_alone)
  in
  let alone (f : Typed.fn) =
    let { Lower.fn; declared_const } =
      Lower.function_alone ~symbols
        ~value:(fun symbol -> Symbol.Map.find_opt symbol interface.values)
        ~structs:typed.structs
        ~is_assignable:(Value_facts.is_assignable find_body)
        ~file ~lines f
    in
    (f.symbol, { fn; declared_const })
  in
  let functions = List.map alone typed.functions in
  let by_symbol = Symbol.Map.of_list functions in
  let find : Core.global -> _ = function
    | Native symbol -> Ok (Symbol.Map.find symbol by_symbol)
    | C_symbol _ | Header_function _ | Header_variable _ | Header_macro _ ->
        Error ()
  in
  let f =
    snd (List.find (fun (s, _) -> String.equal (Symbol.name s) name) functions)
  in
  match call ~floating:At_run_time ~steps ~depth ~bodies ~find f args with
  | Ok value -> Format.printf "%a@." pp_value value
  | Error (Failed { problem = p; places }) -> (
      let text { at; function_ = _ } = Source.Span.text src at in
      let in_function place =
        Format.asprintf "`%s` in %s" (text place) (Symbol.name place.function_)
      in
      match List.rev places with
      | [ place ] -> Format.printf "%s at `%s`@." (problem p) (text place)
      | innermost_first ->
          Format.printf "%s at %s@." (problem p)
            (List.map in_function innermost_first
            |> String.concat "\n  called at "))
  | Error Too_many_steps -> print_endline "too many steps"
  | Error Too_deep -> print_endline "too deep"
  | Error (Stack_full { nested = _ }) ->
      (* The number of calls depends on the platform. *)
      print_endline "stack full"
  | Error (Stopped ()) -> print_endline "stopped"

let int n = Integer { ty = Integer.int; value = Z.of_int n }

let%expect_test "a loop runs until its condition is false" =
  run
    {|
    int triangle(int n) {
        int total = 0;
        for (int i = 1; i <= n; i++) total += i;
        return total;
    }
    |}
    "triangle"
    [ int 3 ];
  [%expect {| 6 |}]

let%expect_test "a function calls another, and itself" =
  run
    {|
    int fib(int n) {
        if (n < 2) {
            return n;
        }
        return fib(n - 1) + fib(n - 2);
    }
    int twice(int n) { return 2 * fib(n); }
    |}
    "twice"
    [ int 10 ];
  [%expect {| 110 |}]

let%expect_test "more nested calls than the limit stop the evaluation" =
  let deep =
    {|
    int deep(int n) {
        if (n == 0) {
            return 0;
        }
        return 1 + deep(n - 1);
    }
    |}
  in
  run ~depth:4 deep "deep" [ int 3 ];
  run ~depth:4 deep "deep" [ int 4 ];
  [%expect {|
    3
    too deep
    |}]

(* [f ()] with a stack of OCaml of at most [words]. *)
let with_stack_limit words f =
  let before = Gc.get () in
  Gc.set { before with stack_limit = words };
  Fun.protect f ~finally:(fun () -> Gc.set before)

let%expect_test "a full stack stops the evaluation before the limit" =
  with_stack_limit 100_000 (fun () ->
      run ~steps:100_000_000 ~depth:100_000_000
        {|
        int deep(int n) {
            if (n == 0) {
                return 0;
            }
            return 1 + deep(n - 1);
        }
        |}
        "deep"
        [ int 10_000_000 ]);
  [%expect {| stack full |}]

let%expect_test "a slice can point into a local array" =
  run
    {|
    int sum(int[] xs) {
        int total = 0;
        for (unsigned long i = 0; i < xs.len; i++) total += xs[i];
        return total;
    }
    int triangle(int n) {
        int[16] values = {};
        for (int i = 0; i < n; i++) values[i] = i + 1;
        return sum(values[..n]);
    }
    |}
    "triangle"
    [ int 4 ];
  [%expect {| 10 |}]

let%expect_test "an index out of bounds stops the evaluation" =
  run
    {|
    int triangle(int n) {
        int[4] values = {};
        for (int i = 0; i < n; i++) values[i] = i + 1;
        return values[0];
    }
    |}
    "triangle"
    [ int 5 ];
  [%expect {| out of bounds at `values[i] = i + 1;` |}]

let%expect_test "an overflow stops the evaluation" =
  run "int next(int n) { return n + 1; }" "next" [ int 2147483647 ];
  [%expect {| overflow at `n + 1` |}]

let%expect_test "a failure says where each function was" =
  run
    {|
    int divide(int a, int b) { return a / b; }
    int down(int n) {
        for (int i = 0; i < 2; i++) {
            if (i == 1) {
                int part = n == 0 ? divide(7, n) : down(n - 1);
                return part;
            }
        }
        return 0;
    }
    int ratio(int n) { return down(n); }
    |}
    "ratio"
    [ int 1 ];
  [%expect
    {|
    division by zero at `a / b` in divide
      called at `divide(7, n)` in down
      called at `down(n - 1)` in down
      called at `down(n)` in ratio
    |}]

let%expect_test "a loop that does not end takes too many steps" =
  run "int forever() { while (true) {} }" "forever" [];
  [%expect {| too many steps |}]

let%expect_test "a pointer sees what is written after it is taken" =
  run
    {|
    int later() {
        int[4] values = {};
        int* p = &values[1];
        values[1] = 7;
        return *p;
    }
    |}
    "later" [];
  [%expect {| 7 |}]

let%expect_test "a pointer to a local of a call that has returned is freed" =
  run
    {|
    int* local() {
        int n = 1;
        return &n;
    }
    int read() { return *local(); }
    |}
    "read" [];
  [%expect {| freed at `return *local();` |}]

let%expect_test "the result can point to a local" =
  run
    {|
    int* local() {
        int n = 1;
        return &n;
    }
    |}
    "local" [];
  [%expect {| a pointer into a local, 0 steps in |}]

let%expect_test "structs are copied, and a member is set alone" =
  run
    {|
    type Point = struct { int x; int y; };
    Point moved(Point p) {
        Point q = p;
        q.y = q.y + 10;
        return q;
    }
    int sum() {
        Point p = { 1, 2 };
        Point q = moved(p);
        return p.y * 100 + q.y;
    }
    |}
    "sum" [];
  [%expect {| 212 |}]

let%expect_test "a member of a union that is not set cannot be read" =
  run
    {|
    type Number = union { int i; float f; };
    int pun() {
        Number n = { .f = 1.5 };
        return n.i;
    }
    |}
    "pun" [];
  [%expect {| inactive member at `return n.i;` |}]

let%expect_test "a pointer cannot be seen as one to another type" =
  run
    {|
    int pun() {
        int i = 1;
        long* p = (long* )(&i);
        return 0;
    }
    |}
    "pun" [];
  [%expect {| reinterpreted at `p = (long* )(&i)` |}]

let%expect_test "a switch on an enum union selects its case" =
  run
    {|
    type Shape = enum union { int side; int radius; };
    int size(Shape s) {
        switch (s) {
            case .side(n): return n * n;
            case .radius(r): return 3 * r * r;
        }
    }
    int both() {
        Shape a = { .side = 2 };
        Shape b = { .radius = 1 };
        return size(a) * 10 + size(b);
    }
    |}
    "both" [];
  [%expect {| 43 |}]

let%expect_test "a string literal can be read" =
  run
    {|
    char second() {
        const char[] text = "hi";
        return text[1];
    }
    |}
    "second" [];
  [%expect {| 105 |}]

let%expect_test "a deferred statement runs at the return" =
  run
    {|
    void add(int* n) { *n = *n + 1; }
    int deferred() {
        int n = 1;
        {
            defer add(&n);
            n = n * 10;
        }
        return n;
    }
    |}
    "deferred" [];
  [%expect {| 11 |}]

let%expect_test "an empty slice points to nothing" =
  run
    {|
    unsigned long empty() {
        int[] xs = {};
        return xs.len;
    }
    |}
    "empty" [];
  [%expect {| 0 |}]

let%expect_test "a function is not null" =
  run
    {|
    int one() { return 1; }
    bool compared() {
        int()*? f = one;
        int()*? none = nullptr;
        return f != none && !(f == nullptr) && none == nullptr;
    }
    |}
    "compared" [];
  [%expect {| true |}]

let%expect_test "two pointers to functions are not compared" =
  run
    {|
    int one() { return 1; }
    int two() { return 2; }
    bool compared() {
        int()* f = one;
        int()* g = two;
        return f != g;
    }
    |}
    "compared" [];
  [%expect {| compares functions at `f != g` |}]

let%expect_test "a pointer to a function is not compared with itself" =
  run
    {|
    int one() { return 1; }
    bool compared() {
        int()* f = one;
        return f == f;
    }
    |}
    "compared" [];
  [%expect {| compares functions at `f == f` |}]

let%expect_test "parts that start at one address are equal" =
  run
    {|
    type Point = struct { int x; int y; };
    type Number = union { int i; float f; };
    bool compared() {
        Point s = {};
        int[4] a = {};
        Number u = {};
        int[2][2] m = {};
        return (void*)&s == (void*)&s.x
            && (void*)&a == (void*)&a[0]
            && (void*)&u.i == (void*)&u.f
            && (void*)&m[0] == (void*)&m[0][0];
    }
    |}
    "compared" [];
  [%expect {| true |}]

let%expect_test "parts that start at different addresses are not equal" =
  run
    {|
    type Point = struct { int x; int y; };
    type Mixed = union { int i; Point p; };
    bool compared() {
        Point s = {};
        int[4] a = {};
        Mixed u = {};
        int n = 0;
        int* p = &a[0];
        return &s.x != &s.y
            && &a[0] != &a[1]
            && (void*)&u.i != (void*)&u.p.y
            && (void*)&s != (void*)&s.y
            && &n != &s.x
            && &p[4] != &p[3];
    }
    |}
    "compared" [];
  [%expect {| true |}]

let%expect_test "one past the end is not compared with the next member" =
  run
    {|
    type Halves = struct { int[2] a; int[2] b; };
    bool compared() {
        Halves s = {};
        int* p = &s.a[0];
        int* end = &p[2];
        return end == &s.b[0];
    }
    |}
    "compared" [];
  [%expect {| not constant at `end == &s.b[0]` |}]

let%expect_test "one past the end is not compared with another local" =
  run
    {|
    bool compared() {
        int[2] a = {};
        int[2] b = {};
        int* p = &a[0];
        int* end = &p[2];
        return end == &b[0];
    }
    |}
    "compared" [];
  [%expect {| not constant at `end == &b[0]` |}]

(* A program has such a text only where `char` is signed, which it is not on every
   machine, so it is an argument here. *)
let%expect_test "a unit of a text is a value of the type of its characters" =
  let text element : value =
    Pointer
      {
        target = Text { element; units = Iarray.of_list [ 0xff ] };
        path = [ Element { index = 0; length = 2 } ];
        pointee = Integer element;
      }
  in
  run
    {|
    int first(const signed char* text) {
        return text[0];
    }
    |}
    "first"
    [ text (Ranked (Char, Signed)) ];
  run
    {|
    int first(const unsigned char* text) {
        return text[0];
    }
    |}
    "first"
    [ text (Ranked (Char, Unsigned)) ];
  [%expect {|
    -1
    255
    |}]
