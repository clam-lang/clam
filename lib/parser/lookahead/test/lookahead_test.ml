open Machinery

let state src = make (Lexer.run src).tokens

let pp_shape ppf (shape : Type_ahead.shape) =
  Format.pp_print_string ppf
    (match shape with
    | Type_only -> "only a type"
    | Name_like -> "like a name"
    | Call_like -> "like a call"
    | Operator_like -> "like operators")

(* The type each text starts with, and what else it could be. *)
let types =
  List.iter @@ fun src ->
  let st = state src in
  match Lookahead.type_ st 0 with
  | Some { stop; shape } ->
      Format.printf "%s -> %s, %a@." src
        (spelled st { first = 0; last = stop })
        pp_shape shape
  | None -> Format.printf "%s -> no type@." src

let statements =
  List.iter @@ fun src ->
  Format.printf "%s -> %s@." src
    (if Lookahead.begins_declaration (state src) 0 then "declaration"
     else "expression")

let%expect_test "names, paths and type arguments" =
  types
    [
      "T x";
      "m::n::T x";
      "m::1";
      "Vec<int> v";
      "Map<K, Vec<V>> m";
      "Pair<auto, int[3]> p";
      "a < b > c";
      "a < b && c > d";
      "a < b";
      "Vec<> v";
      "Vec<T,> v";
      "Vec<1> v";
    ];
  [%expect
    {|
    T x -> T, like a name
    m::n::T x -> m::n::T, like a name
    m::1 -> m, like a name
    Vec<int> v -> Vec<int>, only a type
    Map<K, Vec<V>> m -> Map<K, Vec<V>>, only a type
    Pair<auto, int[3]> p -> Pair<auto, int[3]>, only a type
    a < b > c -> a < b >, only a type
    a < b && c > d -> no type
    a < b -> no type
    Vec<> v -> no type
    Vec<T,> v -> no type
    Vec<1> v -> no type
    |}]

let%expect_test "suffixes and qualifiers" =
  types
    [
      "T* p";
      "T*?*const* p";
      "T? x";
      "T[] xs";
      "T[*] xs";
      "T[4] xs";
      "T[n + (1][2] xs";
      "T[4 xs";
      "xs[a..b]";
      "xs[..]";
      "xs[ys[a..b]]";
      "const T x";
      "T const x";
      "T[2] const x";
      "T (*f)(int)";
    ];
  [%expect
    {|
    T* p -> T*, only a type
    T*?*const* p -> T*?*const*, only a type
    T? x -> T?, only a type
    T[] xs -> T[], only a type
    T[*] xs -> T[*], only a type
    T[4] xs -> T[4], like a name
    T[n + (1][2] xs -> T[n + (1][2], like a name
    T[4 xs -> no type
    xs[a..b] -> no type
    xs[..] -> no type
    xs[ys[a..b]] -> xs[ys[a..b]], like a name
    const T x -> const T, only a type
    T const x -> T const, only a type
    T[2] const x -> T[2] const, only a type
    T (*f)(int) -> T, like a name
    |}]

let%expect_test "function types" =
  types
    [
      "f() x";
      "f(a, b) x";
      "f(a, b[2], g(c)) x";
      "f(a x) y";
      "f(a*) y";
      "f(int) y";
      "f([[maybe_unused]] a) y";
      "f(a)[[unsequenced]]* y";
      "f()[[unsequenced]] [[b]](a)* y";
      "f(a)[[unsequenced";
      "f(a, ...) y";
      "f(...) y";
      "f(a, ..., b) y";
      "f(a,) y";
      "f(1) y";
      "f(a + b) y";
      "f(a x[3]) y";
      "f(a)(b)* y";
      "f(a";
      "f(a)::T y";
      "f(a)::m::T<int>* y";
      "f(a)::1";
    ];
  [%expect
    {|
    f() x -> f(), like a call
    f(a, b) x -> f(a, b), like a call
    f(a, b[2], g(c)) x -> f(a, b[2], g(c)), like a call
    f(a x) y -> f(a x), only a type
    f(a*) y -> f(a*), only a type
    f(int) y -> f(int), only a type
    f([[maybe_unused]] a) y -> f([[maybe_unused]] a), only a type
    f(a)[[unsequenced]]* y -> f(a)[[unsequenced]]*, only a type
    f()[[unsequenced]] [[b]](a)* y -> f()[[unsequenced]] [[b]](a)*, only a type
    f(a)[[unsequenced -> no type
    f(a, ...) y -> f(a, ...), only a type
    f(...) y -> no type
    f(a, ..., b) y -> no type
    f(a,) y -> no type
    f(1) y -> no type
    f(a + b) y -> no type
    f(a x[3]) y -> no type
    f(a)(b)* y -> f(a)(b)*, only a type
    f(a -> no type
    f(a)::T y -> f(a)::T, only a type
    f(a)::m::T<int>* y -> f(a)::m::T<int>*, only a type
    f(a)::1 -> f(a)::, only a type
    |}]

(* An operator waits for an operand, which is in parentheses. *)
let%expect_test "function types that could be a product or comparisons" =
  types
    [
      "a * (b) y";
      "a ** (b) y";
      "a * (b * c) y";
      "a * (b)[2] y";
      "a * (b)(c) y";
      "a * (b) * (c) y";
      "a(b * c) y";
      "a(b * (c), d) y";
      "a < b > (c) y";
      "a(b < c, d > (e)) y";
      "a * y";
      "a * (b) * y";
      "a * () y";
      "a * (int) y";
      "a * (b c) y";
      "a * (b*) y";
      "a * const (b) y";
      "a *[2] y";
      "a * ([[maybe_unused]] b * c) y";
      "const a * (b) y";
      "a? (b) y";
      "a * (b + c) y";
      "a * (*b) y";
    ];
  [%expect
    {|
    a * (b) y -> a * (b), like operators
    a ** (b) y -> a ** (b), like operators
    a * (b * c) y -> a * (b * c), like operators
    a * (b)[2] y -> a * (b)[2], like operators
    a * (b)(c) y -> a * (b)(c), like operators
    a * (b) * (c) y -> a * (b) * (c), like operators
    a(b * c) y -> a(b * c), like operators
    a(b * (c), d) y -> a(b * (c), d), like operators
    a < b > (c) y -> a < b > (c), like operators
    a(b < c, d > (e)) y -> a(b < c, d > (e)), like operators
    a * y -> a *, only a type
    a * (b) * y -> a * (b) *, only a type
    a * () y -> a * (), only a type
    a * (int) y -> a * (int), only a type
    a * (b c) y -> a * (b c), only a type
    a * (b*) y -> a * (b*), only a type
    a * const (b) y -> a * const (b), only a type
    a *[2] y -> a *[2], only a type
    a * ([[maybe_unused]] b * c) y -> a * ([[maybe_unused]] b * c), only a type
    const a * (b) y -> const a * (b), only a type
    a? (b) y -> a? (b), only a type
    a * (b + c) y -> no type
    a * (*b) y -> a *, only a type
    |}]

let%expect_test "keyword types are skipped by their brackets" =
  types
    [
      "unsigned long long x";
      "_BitInt(12) x";
      "struct { int a; } x";
      "struct { 1 + ; } x";
      "struct { int a; x";
      "union m::tag x";
      "struct tag { int a; } x";
      "enum { A, B } x";
      "enum : int { A } x";
      "enum union : char { int a; } x";
      "enum m::color x";
      "typeof(x + 1) y";
      "typeof_unqual(T*) y";
      "typeof(x y";
      "_Atomic(int) x";
      "_Atomic int x";
      "Vec<struct { int a; }> v";
      "f(typeof(x)) y";
    ];
  [%expect
    {|
    unsigned long long x -> unsigned long long, only a type
    _BitInt(12) x -> _BitInt(12), only a type
    struct { int a; } x -> struct { int a; }, only a type
    struct { 1 + ; } x -> struct { 1 + ; }, only a type
    struct { int a; x -> no type
    union m::tag x -> union m::tag, only a type
    struct tag { int a; } x -> struct tag { int a; }, only a type
    enum { A, B } x -> enum { A, B }, only a type
    enum : int { A } x -> enum : int { A }, only a type
    enum union : char { int a; } x -> enum union : char { int a; }, only a type
    enum m::color x -> enum m::color, only a type
    typeof(x + 1) y -> typeof(x + 1), only a type
    typeof_unqual(T*) y -> typeof_unqual(T*), only a type
    typeof(x y -> no type
    _Atomic(int) x -> _Atomic(int), only a type
    _Atomic int x -> _Atomic int, only a type
    Vec<struct { int a; }> v -> Vec<struct { int a; }>, only a type
    f(typeof(x)) y -> f(typeof(x)), only a type
    |}]

let%expect_test "what begins a declaration" =
  statements
    [
      "T x;";
      "T x = 1;";
      "T x, y;";
      "T * x;";
      "foo(a, b) * c;";
      "a < b > c;";
      "a ? b = c : d;";
      "T[4] buf;";
      "T xs[4];";
      "x = 1;";
      "x;";
      "a * b + c;";
      "a * b(c);";
      "Node* find(Key);";
      "T (x);";
      "a < b && c > d;";
      "xs[4] = 1;";
      "xs[a..b] * p;";
      "a * xs[4];";
      "a ? b : c;";
      "T x";
      "T x)";
      "f(x);";
      "Vec<T>[] = e;";
      "T f(U x) { }";
      "T* f<A, B>() { }";
      "T f(U x);";
      "T f(1) { }";
      "f(x) { }";
    ];
  [%expect
    {|
    T x; -> declaration
    T x = 1; -> declaration
    T x, y; -> declaration
    T * x; -> declaration
    foo(a, b) * c; -> declaration
    a < b > c; -> declaration
    a ? b = c : d; -> declaration
    T[4] buf; -> declaration
    T xs[4]; -> declaration
    x = 1; -> expression
    x; -> expression
    a * b + c; -> expression
    a * b(c); -> expression
    Node* find(Key); -> expression
    T (x); -> expression
    a < b && c > d; -> expression
    xs[4] = 1; -> expression
    xs[a..b] * p; -> expression
    a * xs[4]; -> expression
    a ? b : c; -> expression
    T x -> expression
    T x) -> expression
    f(x); -> expression
    Vec<T>[] = e; -> expression
    T f(U x) { } -> declaration
    T* f<A, B>() { } -> declaration
    T f(U x); -> expression
    T f(1) { } -> expression
    f(x) { } -> expression
    |}]

let%expect_test "attributes are skipped by their brackets" =
  [ "[[a]] x"; "[[a]] [[b(1, [2])]] x"; "x"; "[[a] x"; "[a] x" ]
  |> List.iter (fun src ->
      let st = state src in
      match Lookahead.attributes_end st 0 with
      | Some stop ->
          Format.printf "%s -> %a@." src pp_described (kind_at st stop)
      | None -> Format.printf "%s -> not closed@." src);
  [%expect
    {|
    [[a]] x -> `x`
    [[a]] [[b(1, [2])]] x -> `x`
    x -> `x`
    [[a] x -> not closed
    [a] x -> `[`
    |}]

(* A type nested past the limit is no type, and the scan does not overflow
   the stack on the way to finding that out. *)
let%expect_test "nesting" =
  let nest n = String.concat "" (List.init n (fun _ -> "Vec<")) in
  let closed n = Format.asprintf "%sint%s v" (nest n) (String.make n '>') in
  [ closed 300; closed 5000; nest 100_000 ]
  |> List.iter (fun src ->
      print_endline
        (match Lookahead.type_ (state src) 0 with
        | Some _ -> "a type"
        | None -> "no type"));
  [%expect {|
    a type
    no type
    no type
    |}]
