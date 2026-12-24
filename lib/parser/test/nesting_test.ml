open Show

let repeat n s = String.concat "" (List.init n (fun _ -> s))
let nest n ~before ~after core = repeat n before ^ core ^ repeat n after

(* Text that is read as a type and then again as an expression must not be
   read twice at every level, or 200 levels would never finish. *)
let%expect_test "200 levels of nesting parse cleanly" =
  let n = 200 in
  List.iter errors
    [
      "int a = " ^ nest n ~before:"(" ~after:")" "x" ^ ";";
      "int a = " ^ nest n ~before:"xs[" ~after:"]" "0" ^ ";";
      "int a = " ^ nest n ~before:"(xs[" ~after:"])" "0" ^ ";";
      "int a = " ^ nest n ~before:"(xs[1.." ~after:"])" "0" ^ ";";
      "int a = sizeof" ^ nest n ~before:"(" ~after:")" "x" ^ ";";
      "int a = " ^ nest n ~before:"sizeof (xs[" ~after:"])[0]" "0" ^ ";";
      "int a = " ^ nest n ~before:"sizeof (T[" ~after:"]){ 0 }" "1" ^ ";";
      "int a = " ^ nest n ~before:"#m((xs[" ~after:"]))" "0" ^ ";";
      "int a = " ^ nest n ~before:"(f(xs[" ~after:"]))" "0" ^ ";";
      "int a = " ^ nest n ~before:"{ " ~after:" }" "0" ^ ";";
      nest n ~before:"Vec<" ~after:">" "int" ^ " v;";
      nest n ~before:"int(" ~after:")" "int" ^ "* f;";
      nest n ~before:"struct { " ~after:" } s;" "int x;";
      "void f() " ^ nest n ~before:"{" ~after:"}" "g();";
      "void f() { " ^ nest n ~before:"if (x) " ~after:"" "g();" ^ " }";
      "void f() { x = " ^ nest n ~before:"a ? " ~after:" : c" "b" ^ "; }";
      "void f() { " ^ nest n ~before:"T[(xs[" ~after:"])]" "1" ^ " x; }";
      "void f() { " ^ nest n ~before:"xs[(ys[" ~after:"])]" "1" ^ " = 0; }";
      "void f() { if ("
      ^ nest n ~before:"T[(xs[" ~after:"])]" "1"
      ^ " x = 0) {} }";
      nest n ~before:"module m { " ~after:" }" "int x;";
      "module m = "
      ^ nest n ~before:"switch (x) { case a: " ~after:"; }" "b"
      ^ ";";
    ];
  [%expect {| |}]

(* Wrapping the left operand must not move what was read before it. *)
let%expect_test "long chains of operators parse cleanly" =
  let n = 50_000 in
  List.iter errors
    [
      "int a = " ^ repeat n "x + " ^ "1;";
      "int a = x" ^ repeat n ".y[0](1)" ^ ";";
      "int a = f(" ^ repeat n "x, " ^ "1);";
    ];
  [%expect {| |}]

let%expect_test "a mistake at the bottom of a deep nest is reported once" =
  let n = 200 in
  List.iter errors
    [
      "int a = " ^ repeat n "(xs[" ^ "0;";
      "int a = " ^ nest n ~before:"(xs[" ~after:"])" "+" ^ ";";
      "void f() " ^ repeat n "{ ";
      "void f() { x = " ^ repeat 23 "a ? " ^ "; }";
      "void f() { x = " ^ repeat 40 "a ? " ^ "b; }";
      "void f() { x = " ^ repeat n "a ? " ^ "b; }";
    ];
  [%expect
    {|
    t:1:810: error: expected `]`, found `;`
    t:1:810: error: expected an expression, found `]`
    t:1:410: error: expected `}`, found the end of the file
    t:1:108: error: expected an expression, found `;`
    t:1:177: error: expected `:`, found `;`
    t:1:817: error: expected `:`, found `;`
    |}]

let%expect_test "nesting past the limit is reported, once" =
  let n = 5000 in
  List.iter errors
    [
      "int a = " ^ nest n ~before:"(" ~after:")" "x" ^ ";";
      "int a = " ^ repeat n "!" ^ "x;";
      "int a = " ^ repeat n "x ? y : " ^ "z;";
      "void f() { " ^ repeat n "x = " ^ "0; }";
      "int a = " ^ nest n ~before:"(xs[" ~after:"])" "0" ^ ";";
      nest n ~before:"Vec<" ~after:">" "int" ^ " v;";
      "void f() " ^ nest n ~before:"{" ~after:"}" "g();";
      "void f() { " ^ repeat n "if (x) " ^ "g(); }";
      nest n ~before:"module m { " ~after:" }" "int x;";
      "void f() { x = " ^ nest 20_000 ~before:"a ? " ~after:" : c" "b" ^ "; }";
    ];
  [%expect
    {|
    t:1:4104: error: nesting must not be more than 4096 levels deep
    t:1:4104: error: nesting must not be more than 4096 levels deep
    t:1:32765: error: nesting must not be more than 4096 levels deep
    t:1:16388: error: nesting must not be more than 4096 levels deep
    t:1:8198: error: nesting must not be more than 4096 levels deep
    t:1:16381: error: nesting must not be more than 4096 levels deep
    t:1:25006: error: expected `,` or `>`, found `;`
    t:1:4106: error: nesting must not be more than 4096 levels deep
    t:1:28674: error: nesting must not be more than 4096 levels deep
    t:1:45057: error: nesting must not be more than 4096 levels deep
    t:1:16388: error: nesting must not be more than 4096 levels deep
    |}]
