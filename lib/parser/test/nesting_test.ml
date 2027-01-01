open Show

let repeat n s = String.concat "" (List.init n (fun _ -> s))

let nest n ~before ~after core =
  Format.asprintf "%s%s%s" (repeat n before) core (repeat n after)

(* What could be a type or an expression is looked at ahead at every level,
   which must not make a deep nest slow. *)
let%expect_test "200 levels of nesting parse cleanly" =
  let n = 200 in
  List.iter errors
    [
      Format.asprintf "int a = %s;" (nest n ~before:"(" ~after:")" "x");
      Format.asprintf "int a = %s;" (nest n ~before:"(x * " ~after:")" "x");
      Format.asprintf "int a = %s;" (nest n ~before:"xs[" ~after:"]" "0");
      Format.asprintf "int a = %s;" (nest n ~before:"(xs[" ~after:"])" "0");
      Format.asprintf "int a = %s;" (nest n ~before:"(xs[1.." ~after:"])" "0");
      Format.asprintf "int a = sizeof%s;" (nest n ~before:"(" ~after:")" "x");
      Format.asprintf "int a = %s;"
        (nest n ~before:"sizeof (xs[" ~after:"])[0]" "0");
      Format.asprintf "int a = %s;"
        (nest n ~before:"sizeof (T[" ~after:"]){ 0 }" "1");
      Format.asprintf "int a = %s;" (nest n ~before:"#m((xs[" ~after:"]))" "0");
      Format.asprintf "int a = %s;" (nest n ~before:"(f(xs[" ~after:"]))" "0");
      Format.asprintf "int a = %s;" (nest n ~before:"{ " ~after:" }" "0");
      Format.asprintf "%s v;" (nest n ~before:"Vec<" ~after:">" "int");
      Format.asprintf "%s* f;" (nest n ~before:"int(" ~after:")" "int");
      nest n ~before:"struct { " ~after:" } s;" "int x;";
      Format.asprintf "void f() %s" (nest n ~before:"{" ~after:"}" "g();");
      Format.asprintf "void f() { %s }"
        (nest n ~before:"if (x) " ~after:"" "g();");
      Format.asprintf "void f() { x = %s; }"
        (nest n ~before:"a ? " ~after:" : c" "b");
      Format.asprintf "void f() { %s x; }"
        (nest n ~before:"T[(xs[" ~after:"])]" "1");
      Format.asprintf "void f() { %s = 0; }"
        (nest n ~before:"xs[(ys[" ~after:"])]" "1");
      Format.asprintf "void f() { if (%s x = 0) {} }"
        (nest n ~before:"T[(xs[" ~after:"])]" "1");
      nest n ~before:"module m { " ~after:" }" "int x;";
      Format.asprintf "module m = %s;"
        (nest n ~before:"switch (x) { case a: " ~after:"; }" "b");
    ];
  [%expect {| |}]

(* Looking ahead for a type that never ends must not be done again from
   every level: each of these is 20,000 levels that nothing closes. *)
let%expect_test "what is never closed is looked at once" =
  let n = 20_000 in
  List.iter errors
    [
      Format.asprintf "void f() { %s" (repeat n "a<");
      Format.asprintf "void f() { %s" (repeat n "x[");
      Format.asprintf "void f() { y = %s" (repeat n "(x[");
      Format.asprintf "void f() { %s" (repeat n "f(");
      Format.asprintf "void f() { y = %s" (repeat n "sizeof((");
      Format.asprintf "void f() { y = %s" (repeat n "#m(a[");
    ];
  [%expect
    {|
    t:1:40012: error: expected an expression, found the end of the file
    t:1:8200: error: nesting limit reached
    t:1:40012: error: expected `]`, found the end of the file
    t:1:6157: error: nesting limit reached
    t:1:60016: error: expected `]`, found the end of the file
    t:1:8200: error: nesting limit reached
    t:1:40012: error: expected `,` or `)`, found the end of the file
    t:1:16392: error: nesting limit reached
    t:1:160016: error: expected `)`, found the end of the file
    t:1:10251: error: nesting limit reached
    t:1:100016: error: expected `]`, found the end of the file
    |}]

(* What parsing allocates grows with the steps it takes and, unlike the time,
   is the same in every run. *)
let words_to_parse src =
  let tokens = (Lexer.run src).tokens in
  let before = Gc.minor_words () in
  ignore (Parser.parse_file tokens);
  Gc.minor_words () -. before

let%expect_test "chains and nests are looked at once" =
  let growth name chain =
    let words n =
      words_to_parse (Format.asprintf "int a = %s;" (chain (repeat n)))
    in
    Format.printf "%s: %s@." name
      (if words 1000 < 3. *. words 500 then "linear" else "more than linear")
  in
  growth "(T)(T)x" (fun repeat -> repeat "(T)" ^ "x");
  growth "(T)(T){ 1 }" (fun repeat -> repeat "(T)" ^ "{ 1 }");
  growth "(T)(T)(int)x" (fun repeat -> repeat "(T)" ^ "(int)x");
  growth "(T)(U*)(T)(U*)x" (fun repeat -> repeat "(T)(U*)" ^ "x");
  growth "(f(a))(f(a))x" (fun repeat -> repeat "(f(a))" ^ "x");
  growth "(T[0 0])(T[0 0])x" (fun repeat -> repeat "(T[0 0])" ^ "x");
  growth "(T)(T)(x)" (fun repeat -> repeat "(T)" ^ "(x)");
  growth "(T)(T)-x" (fun repeat -> repeat "(T)" ^ "-x");
  growth "(T)(T)(1)" (fun repeat -> repeat "(T)" ^ "(1)");
  growth "(T)((T)(1))" (fun repeat -> repeat "(T)(" ^ "1" ^ repeat ")");
  growth "(T)(T)" (fun repeat -> repeat "(T)");
  growth "(x * (x * x))" (fun repeat -> repeat "(x * " ^ "x" ^ repeat ")");
  growth "(x < x > (x))" (fun repeat -> repeat "(x < x > " ^ "(x)" ^ repeat ")");
  growth "f(x * (f(x * (x))))" (fun repeat ->
      repeat "f(x * (" ^ "x" ^ repeat "))");
  [%expect
    {|
    (T)(T)x: linear
    (T)(T){ 1 }: linear
    (T)(T)(int)x: linear
    (T)(U*)(T)(U*)x: linear
    (f(a))(f(a))x: linear
    (T[0 0])(T[0 0])x: linear
    (T)(T)(x): linear
    (T)(T)-x: linear
    (T)(T)(1): linear
    (T)((T)(1)): linear
    (T)(T): linear
    (x * (x * x)): linear
    (x < x > (x)): linear
    f(x * (f(x * (x)))): linear
    |}]

(* Wrapping the left operand must not move what was read before it. *)
let%expect_test "long chains of operators parse cleanly" =
  let n = 50_000 in
  List.iter errors
    [
      Format.asprintf "int a = %s1;" (repeat n "x + ");
      Format.asprintf "int a = x%s;" (repeat n ".y[0](1)");
      Format.asprintf "int a = f(%s1);" (repeat n "x, ");
    ];
  [%expect {| |}]

let%expect_test "a mistake at the bottom of a deep nest is reported once" =
  let n = 200 in
  List.iter errors
    [
      Format.asprintf "int a = %s0;" (repeat n "(xs[");
      Format.asprintf "int a = %s;" (nest n ~before:"(xs[" ~after:"])" "+");
      Format.asprintf "void f() %s" (repeat n "{ ");
      Format.asprintf "void f() { x = %s; }" (repeat 23 "a ? ");
      Format.asprintf "void f() { x = %sb; }" (repeat 40 "a ? ");
      Format.asprintf "void f() { x = %sb; }" (repeat n "a ? ");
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
      Format.asprintf "int a = %s;" (nest n ~before:"(" ~after:")" "x");
      Format.asprintf "int a = %sx;" (repeat n "!");
      Format.asprintf "int a = %sz;" (repeat n "x ? y : ");
      Format.asprintf "int a = %s;" (nest n ~before:"(xs[" ~after:"])" "0");
      Format.asprintf "%s v;" (nest n ~before:"Vec<" ~after:">" "int");
      Format.asprintf "void f() %s" (nest n ~before:"{" ~after:"}" "g();");
      Format.asprintf "void f() { %sg(); }" (repeat n "if (x) ");
      nest n ~before:"module m { " ~after:" }" "int x;";
      Format.asprintf "void f() { x = %s; }"
        (nest 20_000 ~before:"a ? " ~after:" : c" "b");
    ];
  [%expect
    {|
    t:1:4104: error: nesting limit reached
    t:1:4104: error: nesting limit reached
    t:1:32765: error: nesting limit reached
    t:1:8198: error: nesting limit reached
    t:1:16381: error: nesting limit reached
    t:1:25006: error: expected `,` or `>`, found `;`
    t:1:4106: error: nesting limit reached
    t:1:28674: error: nesting limit reached
    t:1:45057: error: nesting limit reached
    t:1:16392: error: nesting limit reached
    |}]
