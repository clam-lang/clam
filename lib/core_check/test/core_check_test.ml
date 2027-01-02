open Core

let lowered src =
  let { Front_end.interface; typed } = Front_end.check src in
  Lower.run ~symbols:(Front_end.symbols typed) ~interface
    ~inherited:Lower.nothing_inherited
    ~file:(Path.of_string "main.clm")
    ~text:src typed

let show ?(subject = Core_check.Module) core =
  match Core_check.run subject core with
  | Ok () -> print_endline "ok"
  | Error reason -> print_endline reason

(* What Lower never makes: the module with another body for each function. *)
let with_body src body =
  let ({ functions; _ } as core) = lowered src in
  let with_body (f : fn) =
    let stmt kind : stmt = { kind; span = f.span } in
    { f with body = List.map stmt (body f) }
  in
  let functions = List.map with_body functions in
  show { core with functions }

let int = Integer.int
let unqualified = Core_type.unqualified
let pointer_to = Core_type.pointer_to
let slice_of = Core_type.slice_of
let address_of place = Address_of { place; slot = Core_type.of_place place }
let const ty = { (Core_type.unqualified ty) with access = Qualifier.read_only }

let volatile ty =
  {
    (Core_type.unqualified ty) with
    access = { Qualifier.full_access with volatility = Volatile };
  }

let nine slot : local = { index = 9; kind = Temporary; slot }
let long : Integer.t = Ranked (Long, Signed)
let integer ty value : constant = Integer_value { ty; value = Z.of_int value }
let number ty value = Constant (integer ty value)
let local ?(projections = []) local = { root = Local local; projections }
let first ?projections (f : fn) = local ?projections (List.hd f.params)
let computed ty value = Declare (nine (unqualified ty), Some value)
let at : position = { line = 1; column = 1 }

let function_constant global signature =
  Constant (Function { global; signature })

let named symbol signature = function_constant (Native symbol) signature
let returning e _ = [ Return e ]
let computing ty value _ = [ computed ty value ]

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
      [ computed Bool (Compare (Lt, Load (first f), number long 1)) ]);
  [%expect {| f#0: expected `int`, found `long` in `a%0 < 1` |}];
  with_body "int f() { return 1; }"
    (computing (Integer int)
       (Arith
          { op = Add; ty = int; lhs = number int 1; rhs = number long 1; at }));
  [%expect {| f#0: expected `int`, found `long` in `1 + 1` |}]

let%expect_test "the negative of another type" =
  let negated value _ =
    [ computed (Floating Double) (Floating_negate (Double, value)) ]
  in
  let zero ty = Constant (Floating_value { ty; value = Floating.zero }) in
  with_body "void f() {}" (negated (zero Double));
  [%expect {| ok |}];
  with_body "void f() {}" (negated (zero Float));
  [%expect {| f#0: expected `double`, found `float` in `-0x0p+0` |}];
  with_body "void f() {}" (negated (number int 1));
  [%expect {| f#0: expected `double`, found `int` in `-1` |}]

let%expect_test "operands that cannot be compared" =
  with_body "type S = struct { int a; }; bool f(S s) { return true; }" (fun f ->
      let s = Load (first f) in
      [ computed Bool (Compare (Eq, s, s)) ]);
  [%expect
    {| f#1: expected a number, a `bool`, or a pointer, found `S@9` in `s%0 == s%0` |}]

let%expect_test "the count of a shift can have another type" =
  with_body "int f() { return 1; }"
    (computing (Integer int)
       (Arith
          { op = Shl; ty = int; lhs = number int 1; rhs = number long 1; at }));
  [%expect {| ok |}]

let%expect_test "what is stored, returned and passed" =
  with_body "void f(int a) {}" (fun f ->
      [ Assign (first f, Use (number long 1)) ]);
  [%expect {| f#0: expected `int`, found `long` in `a%0 = 1;` |}];
  with_body "int f() { return 1; }" (returning (number long 1));
  [%expect {| f#0: expected `int`, found `long` in `return 1;` |}];
  with_body "int f() { return 1; }" (fun _ -> [ Return (Constant (Zero Void)) ]);
  [%expect {| f#0: expected `int`, found `void` in `return;` |}];
  let takes_int =
    {
      params = Iarray.of_list [ Integer int ];
      result = Void;
      is_variadic = false;
    }
  in
  let call args ({ symbol; _ } : fn) =
    [ Call { result = None; callee = named symbol takes_int; args } ]
  in
  with_body "void f(int a) {}" (call [ number long 1 ]);
  [%expect {| f#0: expected `int`, found `long` in `f#0(1);` |}];
  with_body "void f(int a) {}" (call []);
  [%expect {| f#0: too few arguments in `f#0();` |}]

let%expect_test "a type that is stored on a place" =
  with_body "type S = struct { int a; unsigned b : 3; }; void f(S s) {}"
    (fun f ->
      let member : member =
        { index = 0; name = Some "a"; is_bit_field = false }
      in
      let projections =
        [ Member { member; slot = unqualified (Integer long) } ]
      in
      [ Return (Load (first f ~projections)) ]);
  [%expect {| f#1: expected `int`, found `long` in `s%0.a` |}];
  with_body "int x = 1; void f() {}" (fun _ ->
      let { variables; _ } = lowered "int x = 1; void f() {}" in
      let ({ symbol; _ } : variable) = List.hd variables in
      let root =
        Global { global = Native symbol; slot = unqualified (Integer long) }
      in
      [ Return (Load { root; projections = [] }) ]);
  [%expect {| f#1: expected `int`, found `long` in `x#0` |}]

let%expect_test "a condition that is not a bool" =
  with_body "void f() {}" (fun _ ->
      [ If { condition = number int 1; then_ = []; else_ = [] } ]);
  [%expect {| f#0: expected `bool`, found `int` in `1` |}]

let%expect_test "only the innermost part is shown" =
  with_body "bool f(int a) { return true; }" (fun f ->
      [ computed Bool (Not (Load (first f ~projections:[ Deref ]))) ]);
  [%expect {| f#0: expected a pointer to a value, found `int` in `*a%0` |}]

(* The module with another value for its last variable. *)
let with_value src value =
  let ({ variables; _ } as core) = lowered src in
  let variables =
    match List.rev variables with
    | last :: before -> List.rev ({ last with value = value last } :: before)
    | [] -> []
  in
  show { core with variables }

let%expect_test "the value of a variable" =
  let src = "int[2] xs = { 1, 2 };" in
  let array values _ : static =
    let values = List.map (fun value : static -> Constant value) values in
    Aggregate
      (Make_array { element = Integer int; values = Iarray.of_list values })
  in
  with_value src (array [ integer int 1 ]);
  [%expect {| xs#0: expected `int[2]`, found `int[1]` |}];
  with_value src (array [ integer int 1; Bool_value true ]);
  [%expect {| xs#0: expected `int`, found `bool` in `(int[2]){1, true}` |}]

let%expect_test "a value that is not constant" =
  with_value "int x = 1;" (fun _ ->
      Cast (Integer int, Constant (integer long 1)));
  [%expect {| x#0: expected a cast to a pointer in `(int)1` |}];
  with_value "int x = 1; int* p = &x; int* q = &x;" (fun { symbol; slot; _ } ->
      let root = Variable { global = Native symbol; slot } in
      Address_of { root; projections = [ Deref ]; slot });
  [%expect {| q#2: expected the address of a variable in `&*q#2` |}]

let%expect_test "the cast of an address" =
  let src =
    "type S = struct { char a; int b; }; S s = { 1, 2 }; int* p = &s.b;"
  in
  let ({ symbol; slot; _ } : variable) = List.hd (lowered src).variables in
  let root = Variable { global = Native symbol; slot } in
  let s : static = Address_of { root; projections = []; slot } in
  let int_pointer = pointer_to (unqualified (Integer int)) in
  with_value src (fun _ ->
      Cast (int_pointer, Cast (pointer_to (unqualified Void), s)));
  [%expect {| ok |}];
  with_value src (fun _ -> s);
  [%expect {| p#2: expected `int*`, found `S@9*` |}];
  with_value src (fun _ -> Cast (pointer_to (unqualified Void), s));
  [%expect {| p#2: expected `int*`, found `void*` |}];
  let member : member = { index = 0; name = Some "a"; is_bit_field = false } in
  let member = Member { member; slot = unqualified (Integer int) } in
  with_value src (fun _ ->
      Address_of
        {
          root = Variable_at (Cast (pointer_to slot, s));
          projections = [ member ];
          slot = unqualified (Integer int);
        });
  [%expect {| p#2: expected `char`, found `int` in `&((S@9*)&s#1)->a` |}];
  let numbers =
    pointer_to (unqualified (Array { element = Integer int; length = 1 }))
  in
  let element pointer index _ : static =
    let root = Variable_at (Cast (numbers, pointer)) in
    Address_of
      {
        root;
        projections = [ Element index ];
        slot = unqualified (Integer int);
      }
  in
  let first = Index_constant { ty = Integer.size; value = Z.zero } in
  with_value src (element s first);
  [%expect {| ok |}];
  with_value src
    (element (Constant (Null (pointer_to (unqualified Void)))) first);
  [%expect
    {| p#2: expected the address of a variable in `&(*(int[1]*)nullptr)[0]` |}];
  let nine = nine (unqualified (Integer Integer.size)) in
  with_value src (element s (Index_local nine));
  [%expect
    {| p#2: expected the address of a variable in `&(*(int[1]*)&s#1)[%9]` |}]

let%expect_test "an address that promises more than its place has" =
  let src = "type Pair = struct { long a; int b; }; void f(Pair[2]* all) {}" in
  let member index name ty =
    let member = { index; name = Some name; is_bit_field = false } in
    Member { member; slot = unqualified (Integer ty) }
  in
  let element = Element (Index_constant { ty = Integer.size; value = Z.one }) in
  (* The address of a part of a local that is aligned as [whole] says. *)
  let address ~(whole : Qualifier.alignment) projections declared =
    with_body src (fun f ->
        let all = Core_type.pointee (List.hd f.params).slot.ty in
        let whole =
          {
            (nine { all with alignment = whole }) with
            kind = Variable (Some "pairs");
          }
        in
        let place = local ~projections whole in
        let slot = { (Core_type.of_place place) with alignment = declared } in
        let pointer =
          { (nine (unqualified (pointer_to slot))) with index = 10 }
        in
        [
          Declare (whole, None);
          Declare (pointer, Some (Address_of { place; slot }));
        ])
  in
  address ~whole:(More 16) [ element ] (More 16);
  [%expect {| ok |}];
  address ~whole:(More 16) [ element ] Own;
  [%expect {| ok |}];
  address ~whole:(More 32) [ element ] (More 32);
  [%expect
    {| f#1: expected a place for `alignas(32) Pair@12`, found one for `Pair@12`, which is less aligned in `&pairs%9[1]` |}];
  address ~whole:Own [ element ] (More 16);
  [%expect
    {| f#1: expected a place for `alignas(16) Pair@12`, found one for `Pair@12`, which is less aligned in `&pairs%9[1]` |}];
  address ~whole:(Less 1) [ element; member 1 "b" int ] (Less 1);
  [%expect {| ok |}];
  address ~whole:(Less 1) [ element; member 1 "b" int ] Own;
  [%expect
    {| f#1: expected a place for `int`, found one for `alignas(1) int`, which is less aligned in `&pairs%9[1].b` |}]

let%expect_test "pointers that differ only in the alignment behind them" =
  let aligned = { (unqualified (Integer int)) with alignment = More 16 } in
  let copied_to ty f = [ computed ty (Use (Load (first f))) ] in
  with_body "void f(int* p) {}" (copied_to (pointer_to aligned));
  [%expect
    {| f#0: expected `alignas(16) int*`, found `int*` in `alignas(16) int* %9 = p%0;` |}];
  with_body "void f(int[] p) {}" (copied_to (slice_of aligned));
  [%expect
    {| f#0: expected `alignas(16) int[]`, found `int[]` in `alignas(16) int[] %9 = p%0;` |}];
  with_body "void f(int** p) {}"
    (copied_to (pointer_to (unqualified (pointer_to aligned))));
  [%expect
    {| f#0: expected `alignas(16) int**`, found `int**` in `alignas(16) int** %9 = p%0;` |}]

let%expect_test "a slice is a struct" =
  let src = "void f(int[] a) {}" in
  let int_slot = unqualified (Integer int) in
  let null = Constant (Null (pointer_to int_slot)) in
  let slice values = Aggregate (Make_struct (slice_of int_slot, values)) in
  let computing value _ = [ computed (slice_of int_slot) value ] in
  with_body src (computing (slice [ null; number Integer.size 0 ]));
  [%expect {| ok |}];
  with_body src (computing (slice [ null; number int 0 ]));
  [%expect
    {| f#0: expected `unsigned long`, found `int` in `(int[]){.ptr = nullptr, .len = 0}` |}];
  with_body src (computing (slice [ null ]));
  [%expect {| f#0: expected 2 members, found 1 in `(int[]){nullptr}` |}];
  let member : member =
    { index = 1; name = Some "len"; is_bit_field = false }
  in
  let projections = [ Member { member; slot = unqualified (Integer int) } ] in
  with_body src (fun f -> [ Return (Load (first f ~projections)) ]);
  [%expect {| f#0: expected `unsigned long`, found `int` in `a%0.len` |}]

let%expect_test "the payload of an enum union" =
  let src =
    "type E = enum union { int a; void b; }; type S = struct { int a; }; void \
     f(E e, S s) {}"
  in
  let member index : member =
    { index; name = Some "a"; is_bit_field = false }
  in
  let payload index ty f =
    let projections =
      [ Member { member = member index; slot = unqualified ty } ]
    in
    [ computed ty (Use (Load (first f ~projections))) ]
  in
  with_body src (payload 0 (Integer int));
  [%expect {| ok |}];
  with_body src (payload 0 (Integer long));
  [%expect {| f#2: expected `int`, found `long` in `e%0.a` |}];
  with_body src (payload 2 (Integer int));
  [%expect {| f#2: there is no member 2 in `e%0.a` |}];
  let union nth ({ params; _ } : fn) =
    (* The parameters of one function in a test. *)
    match ((List.nth [@alert "-slow_search"]) params nth).slot.ty with
    | Adt id as ty ->
        let value = number int 1 in
        [
          computed ty (Aggregate (Make_union { id; member = member 0; value }));
        ]
    | _ -> failwith "the type of a parameter"
  in
  with_body src (union 0);
  [%expect {| f#2: expected a union, found `E@9` in `(E@9){.a = 1}` |}];
  with_body src (union 1);
  [%expect {| f#2: expected a union, found `S@49` in `(S@49){.a = 1}` |}]

let%expect_test "the address of a bit-field" =
  let src = "type S = struct { unsigned b : 3; }; void f(S s) {}" in
  let member : member = { index = 0; name = Some "b"; is_bit_field = true } in
  with_body src (fun f ->
      let ty = Integer (Ranked (Int, Unsigned)) in
      let projections = [ Member { member; slot = unqualified ty } ] in
      [
        computed
          (pointer_to (unqualified ty))
          (address_of (first f ~projections));
      ]);
  [%expect {| f#1: a bit-field has no address in `&s%0.b` |}]

let%expect_test "a value of an abstract type" =
  let stack =
    Symbol.make (Symbol.Module_id.built_in "stack") ~index:0 "Stack"
  in
  let nine ty = nine (unqualified ty) in
  with_body "void f() {}" (fun _ -> [ Declare (nine (Abstract stack), None) ]);
  [%expect
    {| f#0: expected a type whose size is known, found `stack::Stack#0` in `stack::Stack#0 %9;` |}];
  let pointer =
    { (nine (pointer_to (unqualified (Abstract stack)))) with index = 8 }
  in
  let null = Use (Constant (Null pointer.slot.ty)) in
  let after_pointer stmt _ = [ Declare (pointer, Some null); stmt ] in
  let deref = local pointer ~projections:[ Deref ] in
  with_body "void f() {}" (after_pointer (Return (Load deref)));
  [%expect
    {| f#0: expected a type whose size is known, found `stack::Stack#0` in `*%8` |}];
  let address place =
    computed (pointer_to (unqualified (Abstract stack))) (address_of place)
  in
  let index = Index_constant { ty = int; value = Z.one } in
  with_body "void f() {}"
    (after_pointer
       (address (local pointer ~projections:[ Deref_element index ])));
  [%expect
    {| f#0: expected a type whose size is known, found `stack::Stack#0` in `%8[1]` |}];
  with_body "void f() {}" (after_pointer (address deref));
  [%expect {| ok |}];
  let other =
    Symbol.make (Symbol.Module_id.built_in "queue") ~index:0 "Queue"
  in
  with_body "void f() {}"
    (after_pointer
       (Declare
          ( {
              (nine (pointer_to (unqualified (Abstract other)))) with
              index = 10;
            },
            Some (Use (Load (local pointer))) )));
  [%expect
    {| f#0: expected `queue::Queue#0*`, found `stack::Stack#0*` in `queue::Queue#0* %10 = %8;` |}]

let%expect_test "a call through a pointer to a function" =
  let src = "int g(int a) { return a; } int(int)* f() { return g; }" in
  let ({ functions; _ } : t) = lowered src in
  let ({ symbol; _ } : fn) = List.hd functions in
  let g : signature =
    {
      params = Iarray.of_list [ Integer int ];
      result = Integer int;
      is_variadic = false;
    }
  in
  let other : signature =
    {
      params = Iarray.of_list [ Bool ];
      result = Floating Double;
      is_variadic = false;
    }
  in
  let call pointer arg ty _ =
    let result = nine (unqualified ty) in
    [ Call { result = Some result; callee = pointer; args = [ arg ] } ]
  in
  let pointer = function_constant (Native symbol) in
  let yes = Constant (Bool_value true) in
  with_body src (call (pointer g) (number int 1) (Integer int));
  [%expect {| ok |}];
  with_body src (call (pointer g) yes (Integer int));
  [%expect {| g#0: expected `int`, found `bool` in `int %9 = g#0(true);` |}];
  with_body src (call (pointer g) (number int 1) (Floating Double));
  [%expect {| g#0: expected `int`, found `double` in `double %9 = g#0(1);` |}];
  with_body src (call (pointer other) yes (Floating Double));
  [%expect {| g#0: expected `int(int)*`, found `double(bool)*` in `&g#0` |}];
  with_body src (call (number int 1) (number int 1) (Integer int));
  [%expect
    {| g#0: expected a pointer to a function, found `int` in `int %9 = 1(1);` |}]

let%expect_test "a call of a function from a header" =
  let abs = Header_function "abs" in
  let call ?(is_variadic = false) params args ty _ =
    let signature = { params; result = Integer int; is_variadic } in
    let callee = function_constant abs signature in
    [ Call { result = Some (nine (unqualified ty)); callee; args } ]
  in
  let src = "void f() {}" and one = number int 1 in
  let takes_int = Iarray.of_list [ Integer int ] in
  with_body src (call takes_int [ one ] (Integer int));
  [%expect {| ok |}];
  with_body src (call takes_int [ one ] (Integer long));
  [%expect
    {| f#0: expected `int`, found `long` in `long %9 = header::abs(1);` |}];
  with_body src (call takes_int [ one; one ] (Integer int));
  [%expect {| f#0: too many arguments in `int %9 = header::abs(1, 1);` |}];
  with_body src (call ~is_variadic:true takes_int [ one; one ] (Integer int));
  [%expect {| ok |}]

let%expect_test "a macro from a header" =
  let next ?(is_variadic = false) params =
    let signature =
      { params = Iarray.of_list params; result = Integer int; is_variadic }
    in
    function_constant (Header_macro "NEXT") signature
  in
  let call ?(ty = Integer int) callee args _ =
    [ Call { result = Some (nine (unqualified ty)); callee; args } ]
  in
  let src = "void f() {}" and one = number int 1 in
  with_body src (call (next []) []);
  [%expect {| ok |}];
  with_body src (call ~ty:(Integer long) (next []) []);
  [%expect
    {| f#0: expected `int`, found `long` in `long %9 = header::NEXT();` |}];
  with_body src (call (next []) [ one ]);
  [%expect {| f#0: too many arguments in `int %9 = header::NEXT(1);` |}];
  with_body src (call (next [ Integer int ]) [ one ]);
  [%expect {| f#0: a macro with parameters in `int %9 = header::NEXT(1);` |}];
  with_body src (call (next ~is_variadic:true []) []);
  [%expect {| f#0: a macro with parameters in `int %9 = header::NEXT();` |}];
  with_body src (computing (Core_type.of_operand (next [])) (Use (next [])));
  [%expect {| f#0: a macro has no address in `&header::NEXT` |}];
  let slot = unqualified (Integer int) in
  let place =
    { root = Global { global = Header_macro "NEXT"; slot }; projections = [] }
  in
  with_body src (computing (Integer int) (Use (Load place)));
  [%expect {| f#0: a macro is not a variable in `header::NEXT` |}]

let%expect_test "a call that gives a `void`" =
  let src = "void g() {} void f() { g(); }" in
  let ({ functions; _ } : t) = lowered src in
  let ({ symbol; _ } : fn) = List.hd functions in
  let result = nine (unqualified Void) in
  let called result _ =
    let signature =
      { params = Iarray.of_list []; result = Void; is_variadic = false }
    in
    [ Call { result; callee = named symbol signature; args = [] } ]
  in
  with_body src (called None);
  [%expect {| ok |}];
  with_body src (called (Some result));
  [%expect {| g#0: the result is a `void` in `void %9 = g#0();` |}]

let%expect_test "a copy of a `restrict` pointer" =
  let src = "void f(int* restrict p) {}" in
  let int_slot = unqualified (Integer int) in
  let restricted =
    Pointer
      {
        pointee = Integer int;
        access = Qualifier.full_access;
        alignment = Own;
        aliasing = Restrict;
      }
  in
  with_body src (fun f ->
      [ computed (pointer_to int_slot) (Use (Load (first f))) ]);
  [%expect {| ok |}];
  with_body src (fun f ->
      [ computed (pointer_to (unqualified restricted)) (address_of (first f)) ]);
  [%expect {| ok |}];
  with_body src (fun f ->
      let at = pointer_to (unqualified (pointer_to int_slot)) in
      [ computed at (address_of (first f)) ]);
  [%expect
    {| f#0: expected `int**`, found `int* restrict*` in `int** %9 = &p%0;` |}]

let%expect_test "a function that is used as one of another type" =
  let int_slot = unqualified (Integer int) in
  let taking params : signature =
    { params = Iarray.of_list params; result = Void; is_variadic = false }
  in
  let giving result : signature = { (taking []) with result } in
  let plain = pointer_to int_slot in
  let strict =
    Pointer
      {
        pointee = Integer int;
        access = Qualifier.full_access;
        alignment = Own;
        aliasing = Restrict;
      }
  in
  let aligned = pointer_to { int_slot with alignment = More 16 } in
  let behind ty = pointer_to (unqualified ty) in
  let used_as used declared =
    let core = lowered "void run() {}" in
    let f : global = C_symbol { name = "f"; never_returns = false } in
    let use =
      computed (Function_pointer used) (Use (function_constant f used))
    in
    let with_use (run : fn) =
      { run with body = [ ({ kind = use; span = run.span } : stmt) ] }
    in
    show
      {
        core with
        imports = [ Import_function (f, declared) ];
        functions = List.map with_use core.functions;
      }
  in
  (* A caller can be asked for more, and a result can be taken for less. *)
  taking [ plain ] |> used_as (taking [ strict ]);
  taking [ plain ] |> used_as (taking [ aligned ]);
  giving aligned |> used_as (giving plain);
  let calling ty = taking [ Function_pointer (taking [ ty ]) ] in
  calling strict |> used_as (calling plain);
  calling aligned |> used_as (calling plain);
  [%expect {|
    ok
    ok
    ok
    ok
    ok
    |}];
  taking [ strict ] |> used_as (taking [ plain ]);
  taking [ aligned ] |> used_as (taking [ plain ]);
  giving plain |> used_as (giving aligned);
  calling plain |> used_as (calling strict);
  calling plain |> used_as (calling aligned);
  taking [ behind plain ] |> used_as (taking [ behind strict ]);
  taking [ behind plain ] |> used_as (taking [ behind aligned ]);
  let slice_of_aligned = slice_of { int_slot with alignment = More 16 } in
  taking [ slice_of int_slot ] |> used_as (taking [ slice_of_aligned ]);
  [%expect
    {|
    run#0: expected `void(int* restrict)*`, found `void(int*)*` in `&extern::f`
    run#0: expected `void(alignas(16) int*)*`, found `void(int*)*` in `&extern::f`
    run#0: expected `int*()*`, found `alignas(16) int*()*` in `&extern::f`
    run#0: expected `void(void(int*)*)*`, found `void(void(int* restrict)*)*` in `&extern::f`
    run#0: expected `void(void(int*)*)*`, found `void(void(alignas(16) int*)*)*` in `&extern::f`
    run#0: expected `void(int**)*`, found `void(int* restrict*)*` in `&extern::f`
    run#0: expected `void(int**)*`, found `void(alignas(16) int**)*` in `&extern::f`
    run#0: expected `void(int[])*`, found `void(alignas(16) int[])*` in `&extern::f`
    |}]

let%expect_test "what is `const` is not assigned to" =
  let one = Use (number int 1) in
  with_body "void f() {}" (fun _ ->
      [ Declare (nine (const (Integer int)), Some one) ]);
  [%expect
    {| f#0: a local that is `const` and not a parameter in `const int %9 = 1;` |}];
  with_body "void f(const int a) {}" (fun f -> [ Assign (first f, one) ]);
  [%expect {| f#0: assignment to what is `const`: `const int` in `a%0 = 1;` |}];
  with_body "void f(const int* p) {}" (fun f ->
      [ Assign (first f ~projections:[ Deref ], one) ]);
  [%expect {| f#0: assignment to what is `const`: `const int` in `*p%0 = 1;` |}];
  with_body "type S = struct { const int a; }; void f(S s) {}" (fun f ->
      [ Assign (first f, Use (Load (first f))) ]);
  [%expect {| ok |}];
  with_body "type S = struct { const int a; }; void f(S* p) {}" (fun f ->
      let at = first f ~projections:[ Deref ] in
      [ Assign (at, Use (Load at)) ]);
  [%expect {| f#1: assignment to what is `const`: `S@9` in `*p%0 = *p%0;` |}]

let%expect_test "a pointer that loses a `const`" =
  with_body "void f(const int* p) {}" (fun f ->
      let pointer = pointer_to (unqualified (Integer int)) in
      [ computed pointer (Use (Load (first f))) ]);
  [%expect {| f#0: expected `int*`, found `const int*` in `int* %9 = p%0;` |}]

let%expect_test "what is `volatile` has statements of its own" =
  let one = number int 1 in
  let read = nine (unqualified (Integer int)) in
  let src = "void f(volatile int a) {}" in
  with_body src (fun f ->
      [ Read_volatile (read, first f); Write_volatile (first f, one) ]);
  [%expect {| ok |}];
  with_body src (fun f -> [ Declare (read, Some (Use (Load (first f)))) ]);
  [%expect {| f#0: a plain read of what is `volatile` in `a%0` |}];
  with_body src (fun f -> [ Assign (first f, Use one) ]);
  [%expect {| f#0: a plain assignment to what is `volatile` in `a%0 = 1;` |}];
  with_body "void f(int a) {}" (fun f -> [ Read_volatile (read, first f) ]);
  [%expect
    {| f#0: expected a `volatile` place in `int %9 = read volatile a%0;` |}];
  with_body "void f(int a) {}" (fun f -> [ Write_volatile (first f, one) ]);
  [%expect {| f#0: expected a `volatile` place in `write volatile a%0 = 1;` |}];
  let volatile_nine = nine (volatile (Integer int)) in
  with_body "void f() {}" (fun _ -> [ Declare (volatile_nine, Some (Use one)) ]);
  [%expect {| ok |}]

(* In a function that gives an `int`, with a parameter that is a `bool`. *)
let with_locals body =
  with_body "int f(bool a) { return 1; }" (fun f ->
      body ~condition:(Load (first f)))

let one = Use (number int 1)
let temporary = nine (unqualified (Integer int))
let variable = { temporary with kind = Variable (Some "x") }
let set ?projections at = Assign (local ?projections at, one)
let return at = Return (Load (local at))

let stmt kind : stmt =
  {
    kind;
    span =
      Source.Span.make Source.Offset.start_of_file Source.Offset.start_of_file;
  }

let block body = Block (List.map stmt body)
let loop label body = Loop { label; body = List.map stmt body }
let labeled label body = Labeled (label, List.map stmt body)

let if_ condition then_ else_ =
  If { condition; then_ = List.map stmt then_; else_ = List.map stmt else_ }

let%expect_test "a local that is not in scope" =
  with_locals (fun ~condition:_ -> [ return variable ]);
  [%expect {| f#0: a local that is not in scope in `x%9` |}];
  with_locals (fun ~condition:_ -> [ set variable ]);
  [%expect {| f#0: a local that is not in scope in `x%9` |}];
  with_locals (fun ~condition:_ ->
      [ block [ Declare (variable, Some one) ]; return variable ]);
  [%expect {| f#0: a local that is not in scope in `x%9` |}];
  let index =
    Index_local { variable with slot = unqualified (Integer Integer.size) }
  in
  let array =
    {
      variable with
      index = 8;
      slot = unqualified (Array { element = Integer int; length = 1 });
    }
  in
  with_locals (fun ~condition:_ ->
      [
        Declare (array, None);
        Return (Load (local array ~projections:[ Element index ]));
      ]);
  [%expect {| f#0: a local that is not in scope in `x%8[x%9]` |}]

let%expect_test "a local that is declared as something else" =
  let long = nine (unqualified (Integer long)) in
  with_locals (fun ~condition:_ -> [ Declare (long, None); set temporary ]);
  [%expect {| f#0: expected `long`, found `int` in `%9` |}];
  with_locals (fun ~condition:_ -> [ Declare (variable, None); set temporary ]);
  [%expect {| f#0: a local that is declared differently in `%9` |}];
  with_locals (fun ~condition:_ ->
      [ Declare (variable, None); Declare (variable, None) ]);
  [%expect {| f#0: a local that is declared twice in `int x%9;` |}]

let%expect_test "a temporary that is read with no value" =
  with_locals (fun ~condition:_ ->
      [ Declare (temporary, None); return temporary ]);
  [%expect {| f#0: a temporary that may have no value in `%9` |}];
  with_locals (fun ~condition ->
      [
        Declare (temporary, None);
        if_ condition [ set temporary ] [];
        return temporary;
      ]);
  [%expect {| f#0: a temporary that may have no value in `%9` |}];
  with_locals (fun ~condition ->
      [
        Declare (temporary, None);
        if_ condition [ set temporary ] [ set temporary ];
        return temporary;
      ]);
  [%expect {| ok |}];
  with_locals (fun ~condition ->
      [
        Declare (temporary, None);
        if_ condition [ set temporary ] [ Return (number int 2) ];
        return temporary;
      ]);
  [%expect {| ok |}];
  let label = Label 1 in
  with_locals (fun ~condition ->
      [
        Declare (temporary, None);
        labeled label [ if_ condition [ Break label ] []; set temporary ];
        return temporary;
      ]);
  [%expect {| f#0: a temporary that may have no value in `%9` |}];
  with_locals (fun ~condition ->
      [
        Declare (temporary, None);
        labeled label [ set temporary; if_ condition [ Break label ] [] ];
        return temporary;
      ]);
  [%expect {| ok |}];
  with_locals (fun ~condition:_ ->
      [ Declare (variable, None); return variable ]);
  [%expect {| ok |}]

let%expect_test "a temporary that gets a value twice" =
  with_locals (fun ~condition:_ ->
      [ Declare (temporary, Some one); set temporary ]);
  [%expect {| f#0: a temporary that may already have a value in `%9` |}];
  with_locals (fun ~condition ->
      [
        Declare (temporary, None);
        if_ condition [ set temporary ] [];
        set temporary;
      ]);
  [%expect {| f#0: a temporary that may already have a value in `%9` |}];
  let label = Label 1 in
  with_locals (fun ~condition:_ ->
      [ Declare (temporary, None); loop label [ set temporary ] ]);
  [%expect {| f#0: a temporary that may already have a value in `%9` |}];
  with_locals (fun ~condition ->
      [
        loop label
          [
            Declare (temporary, None);
            set temporary;
            if_ condition [ Break label ] [];
          ];
        Return (number int 1);
      ]);
  [%expect {| ok |}];
  with_locals (fun ~condition:_ ->
      [ Declare (variable, Some one); set variable; return variable ]);
  [%expect {| ok |}]

let%expect_test "a pointer to a temporary, and a part of one" =
  let array = Array { element = Integer int; length = 1 } in
  let at = { (nine (unqualified array)) with index = 8 } in
  let zero = Use (Constant (Zero array)) in
  let projections =
    [ Element (Index_constant { ty = Integer.size; value = Z.zero }) ]
  in
  let pointer = pointer_to (unqualified (Integer int)) in
  with_locals (fun ~condition:_ ->
      [
        Declare (at, Some zero);
        computed pointer (address_of (local at ~projections));
      ]);
  [%expect {| f#0: a temporary has no address in `&%8[0]` |}];
  with_locals (fun ~condition:_ ->
      [ Declare (at, Some zero); set at ~projections ]);
  [%expect {| f#0: an assignment to a part of a temporary in `%8[0] = 1;` |}]

let functor_source =
  {|module type Ord {
    type Key;
    type Pair = struct { Key* first; Key* second; };
    int compare(Key a, Key b);
}

module cell(elem : Ord) {
    type Cell = struct { elem::Key key; };
    int checks = 0;

    elem::Key kept(Cell* c) {
        elem::Key key = c.key;
        checks += elem::compare(key, key);
        return key;
    }
}

int main() {
    return 0;
}|}

(* The Core of the functor in [functor_source]. *)
let functor_body () =
  let { Front_end.interface; typed } = Front_end.check functor_source in
  match
    Lower.functors ~symbols:(Front_end.symbols typed) ~interface
      ~file:(Path.of_string "main.clm")
      ~text:functor_source typed
  with
  | [ (_, body) ] -> Lazy.force body
  | _ -> failwith "a source with one functor"

let%expect_test "the body of a functor is not a module" =
  show ~subject:Functor_body (functor_body ());
  [%expect {| ok |}];
  show ~subject:Module (functor_body ());
  [%expect {| Cell@161: `Cell@161` is only in the body of a functor |}]

(* The `elem::Key` of [functor_source]. *)
let parameter_key () =
  let ({ imports; _ } : t) = functor_body () in
  List.find_map
    (function
      | Import_function (_, { params; _ }) -> (
          match Iarray.to_list params with
          | (Abstract _ as key) :: _ -> Some key
          | _ -> None)
      | Import_variable _ -> None)
    imports
  |> Option.get

let%expect_test "what Mono could leave of a functor in a module" =
  let key = parameter_key () in
  let in_function kind =
    with_body "int f() { return 1; }" (fun _ -> [ kind ])
  in
  let null ty =
    computed
      (pointer_to (unqualified ty))
      (Use (Constant (Null (pointer_to (unqualified ty)))))
  in
  in_function (Declare (nine (unqualified key), None));
  [%expect {| f#0: `Key#5` is only in the body of a functor |}];
  in_function (null key);
  [%expect {| f#0: `Key#5` is only in the body of a functor |}];
  let ({ adts; imports; variables; functions; _ } : t) = functor_body () in
  let core = lowered "int f() { return 1; }" in
  show { core with adts };
  [%expect {| Cell@161: `Cell@161` is only in the body of a functor |}];
  show { core with imports };
  [%expect {| an import: `Key#5` is only in the body of a functor |}];
  show { core with variables };
  [%expect {| checks#9: `checks#9` is only in the body of a functor |}];
  show { core with functions };
  [%expect {| kept#10: `kept#10` is only in the body of a functor |}]

let%expect_test "a type with no size that is of no functor" =
  let hidden =
    Symbol.make ~owner:(Module [ "s" ])
      (Symbol.Module_id.of_file ~project_root:(Path.of_string "/")
         (Path.of_string "/main"))
      ~index:50 "Hidden"
  in
  let core = functor_body () in
  let body (f : fn) : stmt list =
    [
      {
        kind = Declare (nine (unqualified (Abstract hidden)), None);
        span = f.span;
      };
    ]
  in
  show ~subject:Functor_body
    {
      core with
      functions =
        List.map (fun (f : fn) -> { f with body = body f }) core.functions;
    };
  [%expect
    {| kept#10: expected a type whose size is known, found `main::Hidden#50` in `main::Hidden#50 %9;` |}]
