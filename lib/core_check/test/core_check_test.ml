open Core

let lowered src =
  let { Front_end.interface; typed } = Front_end.check src in
  Lower.run ~interface ~file:(Path.of_string "main.clm") ~text:src typed

let show core =
  match Core_check.run core with
  | Ok () -> print_endline "ok"
  | Error reason -> print_endline reason

(* What Lower never makes: the module with another body for each function. *)
let with_body src body =
  let ({ functions; _ } as core) = lowered src in
  let functions =
    List.map (fun (f : fn) -> { f with body = body f }) functions
  in
  show { core with functions }

let int = Integer.int
let long : Integer.t = Ranked (Long, Signed)
let number ty value = Constant (Integer_value { ty; value = Z.of_int value })
let first (f : fn) = List.hd f.params
let at : position = { line = 1; column = 1 }
let returning e _ = [ Return e ]

let%expect_test "what Lower makes" =
  show
    (lowered
       {|type S = struct { int a; unsigned b : 3; };
S s = { 1, 2 };
int[2] xs = { 1, 2 };
void* p = &xs;
int*? none = nullptr;
int f(S* s, int i) { s.b += 1; return s.a + xs[i] + (int)s.b; }|});
  [%expect {| ok |}]

let%expect_test "operands of two types" =
  with_body "bool f(int a) { return true; }" (fun f ->
      let a = Load (Local (first f)) in
      [ Return (Compare (Lt, a, number long 1)) ]);
  [%expect {| f#0: expected `int`, found `long` in `a%0 < 1` |}];
  with_body "int f() { return 1; }"
    (returning
       (Arith
          { op = Add; ty = int; lhs = number int 1; rhs = number long 1; at }));
  [%expect {| f#0: expected `int`, found `long` in `1 + 1` |}];
  with_body "int f() { return 1; }"
    (returning
       (Select
          {
            condition = Constant (Bool_value true);
            then_ = number int 1;
            else_ = number long 1;
          }));
  [%expect {| f#0: expected `int`, found `long` in `true ? 1 : 1` |}]

let%expect_test "operands that cannot be compared" =
  with_body "type S = struct { int a; }; bool f(S s) { return true; }" (fun f ->
      let s = Load (Local (first f)) in
      [ Return (Compare (Eq, s, s)) ]);
  [%expect
    {| f#1: expected a number, a `bool`, or a pointer, found `S@9` in `s%0 == s%0` |}]

let%expect_test "the count of a shift can have another type" =
  with_body "int f() { return 1; }"
    (returning
       (Arith
          { op = Shl; ty = int; lhs = number int 1; rhs = number long 1; at }));
  [%expect {| ok |}]

let%expect_test "what is stored, returned and passed" =
  with_body "void f(int a) {}" (fun f ->
      [ Assign (Local (first f), number long 1) ]);
  [%expect {| f#0: expected `int`, found `long` in `a%0 = 1;` |}];
  with_body "int f() { return 1; }" (returning (number long 1));
  [%expect {| f#0: expected `int`, found `long` in `return 1;` |}];
  with_body "int f() { return 1; }" (fun _ -> [ Return (Zero Void) ]);
  [%expect {| f#0: expected `int`, found `void` in `return;` |}];
  with_body "void f(int a) {}" (fun { symbol; _ } ->
      [
        Call
          {
            result = None;
            callee = Direct (Native symbol);
            args = [ number long 1 ];
          };
      ]);
  [%expect {| f#0: expected `int`, found `long` in `f#0(1);` |}];
  with_body "void f(int a) {}" (fun { symbol; _ } ->
      [ Call { result = None; callee = Direct (Native symbol); args = [] } ]);
  [%expect {| f#0: too few arguments in `f#0();` |}]

let%expect_test "a type that is stored on a place" =
  with_body "type S = struct { int a; unsigned b : 3; }; void f(S s) {}"
    (fun f ->
      let member : member =
        { index = 0; name = Some "a"; is_bit_field = false }
      in
      let place = Local (first f) in
      [ Discard (Load (Member { place; member; ty = Integer long })) ]);
  [%expect {| f#1: expected `int`, found `long` in `s%0.a` |}];
  with_body "int x = 1; void f() {}" (fun _ ->
      let { variables; _ } = lowered "int x = 1; void f() {}" in
      let ({ symbol; _ } : variable) = List.hd variables in
      let place = Global { global = Native symbol; ty = Integer long } in
      [ Discard (Load place) ]);
  [%expect {| f#1: expected `int`, found `long` in `x#0` |}]

let%expect_test "a condition that is not a bool" =
  with_body "void f() {}" (fun _ ->
      [ If { condition = number int 1; then_ = []; else_ = [] } ]);
  [%expect {| f#0: expected `bool`, found `int` in `1` |}]

let%expect_test "only the innermost part is shown" =
  with_body "bool f(int a) { return true; }" (fun f ->
      [ Return (Not (Not (Load (Deref (Load (Local (first f))))))) ]);
  [%expect {| f#0: expected a pointer to a value, found `int` in `*a%0` |}]

(* The module with another value for its last variable. *)
let with_value src value =
  let ({ variables; _ } as core) = lowered src in
  let last = List.length variables - 1 in
  let variables =
    List.mapi
      (fun index (v : variable) ->
        if index = last then { v with value = value v } else v)
      variables
  in
  show { core with variables }

let%expect_test "the value of a variable" =
  let src = "int[2] xs = { 1, 2 };" in
  let array values _ = Make_array { element = Integer int; values } in
  with_value src (array [ number int 1 ]);
  [%expect {| xs#0: expected `int[2]`, found `int[1]` |}];
  with_value src (array [ number int 1; Constant (Bool_value true) ]);
  [%expect {| xs#0: expected `int`, found `bool` in `(int[2]){1, true}` |}]

let%expect_test "a value that is not constant" =
  let src = "int x = 1;" in
  let itself ({ symbol; ty; _ } : variable) =
    Global { global = Native symbol; ty }
  in
  with_value src (fun v -> Load (itself v));
  [%expect {| x#0: expected a constant in `x#0` |}];
  with_value src (fun _ ->
      Arith { op = Add; ty = int; lhs = number int 1; rhs = number int 2; at });
  [%expect {| x#0: expected a constant in `1 + 2` |}];
  with_value src (fun _ -> Cast (Integer int, number long 1));
  [%expect {| x#0: expected a constant in `(int)1` |}];
  let src = "int x = 1; int*[1] p = { &x };" in
  let pointers value _ =
    Make_array { element = Pointer (Integer int); values = [ value ] }
  in
  let local : local = { index = 9; name = None; ty = Integer int } in
  with_value src (pointers (Address_of (Local local)));
  [%expect {| p#1: expected the address of a variable in `&%9` |}];
  with_value src
    (pointers (Address_of (Deref (Constant (Null (Pointer (Integer int)))))));
  [%expect {| p#1: expected the address of a variable in `&*nullptr` |}]

let%expect_test "the cast of an address" =
  let src =
    "type S = struct { char a; int b; }; S s = { 1, 2 }; int* p = &s.b;"
  in
  let ({ symbol; ty; _ } : variable) = List.hd (lowered src).variables in
  let s = Address_of (Global { global = Native symbol; ty }) in
  let int_pointer = Pointer (Integer int) in
  with_value src (fun _ -> Cast (int_pointer, Cast (Pointer Void, s)));
  [%expect {| ok |}];
  with_value src (fun _ -> s);
  [%expect {| p#2: expected `int*`, found `S@9*` |}];
  with_value src (fun _ -> Cast (Pointer Void, s));
  [%expect {| p#2: expected `int*`, found `void*` |}];
  let member : member = { index = 0; name = Some "a"; is_bit_field = false } in
  let member_of pointer =
    Address_of (Member { place = Deref pointer; member; ty = Integer int })
  in
  with_value src (fun _ -> member_of (Cast (Pointer ty, s)));
  [%expect {| p#2: expected `char`, found `int` in `((S@9*)&s#1)->a` |}];
  with_value src (fun _ ->
      Address_of
        (Element
           ( Deref
               (Cast
                  ( Pointer (Array { element = Integer int; length = 1 }),
                    Constant (Null (Pointer Void)) )),
             number Integer.size 0 )));
  [%expect
    {| p#2: expected the address of a variable in `&(*(int[1]*)nullptr)[0]` |}]

let%expect_test "the address of a bit-field" =
  let src = "type S = struct { unsigned b : 3; }; void f(S s) {}" in
  let member : member = { index = 0; name = Some "b"; is_bit_field = true } in
  with_body src (fun f ->
      let place = Local (first f) in
      let ty = Integer (Ranked (Int, Unsigned)) in
      [ Discard (Address_of (Member { place; member; ty })) ]);
  [%expect {| f#1: a bit-field has no address in `&s%0.b` |}]

let%expect_test "a value of an abstract type" =
  let stack =
    Symbol.make (Symbol.Module_id.built_in "stack") ~index:0 "Stack"
  in
  let local ty : local = { index = 9; name = None; ty } in
  with_body "void f() {}" (fun _ -> [ Declare (local (Abstract stack), None) ]);
  [%expect
    {| f#0: expected a type whose size is known, found `stack::Stack#0` in `stack::Stack#0 %9;` |}];
  let pointer = local (Pointer (Abstract stack)) in
  let after_pointer stmt _ = [ Declare (pointer, None); stmt ] in
  let value = Load (Local pointer) in
  with_body "void f() {}" (after_pointer (Discard (Load (Deref value))));
  [%expect
    {| f#0: expected a type whose size is known, found `stack::Stack#0` in `*%9` |}];
  with_body "void f() {}"
    (after_pointer
       (Discard (Address_of (Pointed_element (value, number int 1)))));
  [%expect
    {| f#0: expected a type whose size is known, found `stack::Stack#0` in `%9[1]` |}];
  with_body "void f() {}" (after_pointer (Discard (Address_of (Deref value))));
  [%expect {| ok |}];
  let other =
    Symbol.make (Symbol.Module_id.built_in "queue") ~index:0 "Queue"
  in
  with_body "void f() {}"
    (after_pointer
       (Declare
          ({ (local (Pointer (Abstract other))) with index = 10 }, Some value)));
  [%expect
    {| f#0: expected `queue::Queue#0*`, found `stack::Stack#0*` in `queue::Queue#0* %10 = %9;` |}]

let%expect_test "a call through a pointer to a function" =
  let src = "int g(int a) { return a; } int(int)* f() { return g; }" in
  let ({ functions; _ } : t) = lowered src in
  let ({ symbol; _ } : fn) = List.hd functions in
  let g : signature =
    { params = [ Integer int ]; result = Integer int; is_variadic = false }
  in
  let other : signature =
    { params = [ Bool ]; result = Floating Double; is_variadic = false }
  in
  let call pointer arg ty _ =
    let result : local = { index = 9; name = None; ty } in
    [ Call { result = Some result; callee = Through pointer; args = [ arg ] } ]
  in
  let pointer signature =
    Constant (Function { global = Native symbol; signature })
  in
  let yes = Constant (Bool_value true) in
  with_body src (call (pointer g) (number int 1) (Integer int));
  [%expect {| ok |}];
  with_body src (call (pointer g) yes (Integer int));
  [%expect {| g#0: expected `int`, found `bool` in `int %9 = (&g#0)(true);` |}];
  with_body src (call (pointer g) (number int 1) (Floating Double));
  [%expect
    {| g#0: expected `int`, found `double` in `double %9 = (&g#0)(1);` |}];
  with_body src (call (pointer other) yes (Floating Double));
  [%expect {| g#0: expected `int(int)*`, found `double(bool)*` in `&g#0` |}];
  with_body src (call (number int 1) (number int 1) (Integer int));
  [%expect
    {| g#0: expected a pointer to a function, found `int` in `int %9 = 1(1);` |}]

let%expect_test "a call that gives a `void`" =
  let src = "void g() {} void f() { g(); }" in
  let ({ functions; _ } : t) = lowered src in
  let ({ symbol; _ } : fn) = List.hd functions in
  let result : local = { index = 9; name = None; ty = Void } in
  let called result _ =
    [ Call { result; callee = Direct (Native symbol); args = [] } ]
  in
  with_body src (called None);
  [%expect {| ok |}];
  with_body src (called (Some result));
  [%expect {| g#0: the result of a call is a `void` in `void %9 = g#0();` |}]
