let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  let file = Path.of_string "main.clm" in
  let core =
    Lower.run ~symbols:(Front_end.symbols typed) ~interface ~file ~text:src
      typed
  in
  Core_check.run Module core |> Result.iter_error print_endline;
  Format.printf "%a" Core_text.pp core

let%expect_test "a value is held when a later operand has effects" =
  show "int f(int a) { return a + a++; }";
  [%expect
    {|
    int f(int a) {
      int %2 = a;
      int %1 = a;
      a = %1 + 1;
      int %3 = %2 + %1;
      return %3;
    }
    |}]

let%expect_test "a value is not held when nothing follows it" =
  show "int f(int a) { return a++ + a; }";
  [%expect
    {|
    int f(int a) {
      int %1 = a;
      a = %1 + 1;
      int %2 = %1 + a;
      return %2;
    }
    |}]

let%expect_test "calls happen in order, each into a temporary" =
  show "int f(int a) { return f(f(1) + a) - f(2); }";
  [%expect
    {|
    int f(int a) {
      int %1 = f(1);
      int %2 = %1 + a;
      int %3 = f(%2);
      int %4 = f(2);
      int %5 = %3 - %4;
      return %5;
    }
    |}]

let%expect_test "only an operand with effects needs a branch" =
  show
    "bool f(bool a, bool b) { return a && b; } bool g(bool a) { return a || \
     f(a, a); }";
  [%expect
    {|
    bool f(bool a, bool b) {
      bool %2;
      if (a) { %2 = b; } else { %2 = false; }
      return %2;
    }

    bool g(bool a) {
      bool %5;
      if (a) {
        %5 = true;
      } else {
        bool %4 = f(a, a);
        %5 = %4;
      }
      return %5;
    }
    |}]

let%expect_test "a condition is evaluated on each iteration" =
  show "void f(int n) { while (int m = n--; m > 1) { m = 0; } }";
  [%expect
    {|
    void f(int n) {
      int m;
      l1: loop {
        int %4 = n;
        n = %4 - 1;
        m = %4;
        bool %5 = m > 1;
        if (%5) {} else { break l1; }
        m = 0;
      }
    }
    |}]

let%expect_test "a temporary in a condition is declared on each iteration" =
  show "bool f(int n) { while (f(n) && n > 1) {} return true; }";
  [%expect
    {|
    bool f(int n) {
      l1: loop {
        bool %3 = f(n);
        bool %4;
        if (%3) { %4 = n > 1; } else { %4 = false; }
        if (%4) {} else { break l1; }
      }
      return true;
    }
    |}]

let%expect_test "an int as a condition is compared with zero" =
  show "int f(int n) { if (n) return !n ? 1 : 2; else return 3; }";
  [%expect
    {|
    int f(int n) {
      bool %2 = n != 0;
      if (%2) {
        bool %3 = n != 0;
        bool %4 = !%3;
        int %5;
        if (%4) { %5 = 1; } else { %5 = 2; }
        return %5;
      } else {
        return 3;
      }
    }
    |}]

let%expect_test "compound assignment reads the variable first" =
  show "int x = 0; int f() { return 1; } void g() { x += f(); }";
  [%expect
    {|
    int x = 0;

    int f() {
      return 1;
    }

    void g() {
      int %1 = x;
      int %0 = f();
      x = %1 + %0;
    }
    |}]

let%expect_test "a value that is not used" =
  show "void f(int n) { n; n / 0; f(n); n ? f(1) : f(2); }";
  [%expect
    {|
    error 21..22: this operation will fail at run time
    void f(int n) {
      int %1 = n / 0;
      f(n);
      bool %2 = n != 0;
      if (%2) { f(1); } else { f(2); }
    }
    |}]

let%expect_test "extern keeps the name" =
  show
    "extern int putchar(int c); extern int errno; int f() { return \
     putchar(errno); }";
  [%expect
    {|
    import int extern::putchar(int);
    import int extern::errno;

    int f() {
      int %0 = extern::putchar(extern::errno);
      return %0;
    }
    |}]

let%expect_test "continue leaves the body, and the step still runs" =
  show
    "void f(int n) { for (int i = 0; i < n; i++) { if (i) continue; f(i); } }";
  [%expect
    {|
    void f(int n) {
      int i;
      i = 0;
      l2: loop {
        bool %4 = i < n;
        if (%4) {} else { break l2; }
        l3: {
          bool %6 = i != 0;
          if (%6) { break l3; }
          f(i);
        }
        i = i + 1;
      }
    }
    |}]

let%expect_test "do tests its condition after the body" =
  show "void f(int n) { do { if (n) break; } while (n--); }";
  [%expect
    {|
    void f(int n) {
      l1: loop {
        bool %4 = n != 0;
        if (%4) { break l1; }
        int %5 = n;
        n = %5 - 1;
        bool %6 = %5 != 0;
        if (%6) {} else { break l1; }
      }
    }
    |}]

let%expect_test "switch" =
  show
    "void f(int n) { switch (n) { case 1: case 2: f(1); [[fallthrough]]; \
     default: f(2); break; case 3: break; } }";
  [%expect
    {|
    void f(int n) {
      l1: {
        l4: {
          l3: {
            l2: {
              switch (n) {
                case 1: case 2: break l2;
                case 3: break l4;
                default: break l3;
              }
            }
            f(1);
          }
          f(2);
          break l1;
        }
        break l1;
      }
    }
    |}]

let%expect_test "structs and pointers" =
  show
    "type A = struct { B*? next; int n; }; type B = struct { A a; bool b; }; \
     extern B g(); int f(B* p, void* v) { p.a.n = f(p, v); p.a.n += f(p, p); \
     *p = { .b = g().b, .a = { p, 1 } }; if (p.a.next) {} return p.a.n++; }";
  [%expect
    {|
    type A = struct { B*; int; };
    type B = struct { A; bool; };

    import B extern::g();

    int f(B* p, void* v) {
      B* %3 = p;
      int %2 = f(p, v);
      %3->a.n = %2;
      B* %6 = p;
      int %7 = %6->a.n;
      void* %4 = (void*)p;
      int %5 = f(p, %4);
      %6->a.n = %7 + %5;
      B* %10 = p;
      B %8 = extern::g();
      A %9 = (A){p, 1};
      *%10 = (B){%9, %8.b};
      bool %12 = p->a.next != nullptr;
      if (%12) {}
      int %13 = p->a.n;
      p->a.n = %13 + 1;
      return %13;
    }
    |}]

let%expect_test "elements are checked, and held when effects follow" =
  show
    "int g(int[] xs); void f(int[3] a, int[] xs, int* p, int i) { a[i] = xs[i] \
     + p[i]; a[i] = g(xs); a[g(xs)] += 1; xs[i++] = i; g({ 1, 2 }); g({}); }";
  [%expect
    {|
    error 4..5: `g` is declared but not defined
    import int g(int[]);

    void f(int[3] a, int[] xs, int* p, int i) {
      unsigned long %4 = #check_index(i, 3);
      unsigned long %5 = #check_index(i, xs.len);
      a[%4] = xs.ptr[%5] + p[i];
      unsigned long %6 = #check_index(i, 3);
      int %7 = g(xs);
      a[%6] = %7;
      int %8 = g(xs);
      unsigned long %9 = #check_index(%8, 3);
      a[%9] = a[%9] + 1;
      int[] %11 = xs;
      int %10 = i;
      i = %10 + 1;
      unsigned long %12 = #check_index(%10, %11.len);
      %11.ptr[%12] = i;
      int[2] %13;
      %13 = (int[2]){1, 2};
      int* %14 = &%13[0];
      int[] %15 = (int[]){.ptr = %14, .len = 2};
      g(%15);
      int* %16 = (int*)alignof(int);
      int[] %17 = (int[]){.ptr = %16, .len = 0};
      g(%17);
    }
    |}]

let%expect_test "slices" =
  show
    "int g(int[] xs); int[3] m(); void f(int[3] a, int[][] xs, long i, bool c) \
     { int[] s = a; s = a[i..]; s = xs[i][..i]; s = xs[0][i..g(s)]; s = c ? { \
     1 } : a; g(s) + m()[i]; }";
  [%expect
    {|
    error 4..5: `g` is declared but not defined
    error 24..25: `m` is declared but not defined
    import int g(int[]);
    import int[3] m();

    void f(int[3] a, int[][] xs, long i, bool c) {
      int[] s;
      int* %5 = &a[0];
      s = (int[]){.ptr = %5, .len = 3};
      unsigned long %6 = #check_slice_start(i, 3);
      unsigned long %7 = 3 - %6;
      int* %8 = &a[%6];
      s = (int[]){.ptr = %8, .len = %7};
      unsigned long %9 = #check_index(i, xs.len);
      unsigned long %10 = #check_slice_end(i, xs.ptr[%9].len);
      int* %11 = &xs.ptr[%9].ptr[0];
      s = (int[]){.ptr = %11, .len = %10};
      unsigned long %12 = #check_index(0, xs.len);
      int[] %15 = xs.ptr[%12];
      long %14 = i;
      int %13 = g(s);
      unsigned long %16 = #check_slice_end(%13, %15.len);
      unsigned long %17 = #check_slice_start(%14, %16);
      unsigned long %18 = %16 - %17;
      int* %19 = &%15.ptr[%17];
      s = (int[]){.ptr = %19, .len = %18};
      int[] %23;
      int[1] %20;
      if (c) {
        %20 = (int[1]){1};
        int* %21 = &%20[0];
        %23 = (int[]){.ptr = %21, .len = 1};
      } else {
        int* %22 = &a[0];
        %23 = (int[]){.ptr = %22, .len = 3};
      }
      s = %23;
      int %24 = g(s);
      int[3] %25 = m();
      int[3] %26 = %25;
      unsigned long %27 = #check_index(i, 3);
      int %28 = %24 + %26[%27];
    }
    |}]

let%expect_test "string literals" =
  show
    {|extern int puts(const char* s); void f(const char[] s, int i) {
      puts(c"a"); f("ab", 1); "ab"[i]; const char[] t = s.len == 0 ? "" : s; }|};
  [%expect
    {|
    import int extern::puts(const char*);

    void f(const char[] s, int i) {
      extern::puts(c"a");
      const char[] %2 = (const char[]){.ptr = c"ab", .len = 2};
      f(%2, 1);
      const char[] %3 = (const char[]){.ptr = c"ab", .len = 2};
      unsigned long %4 = #check_index(i, %3.len);
      const char[] t;
      bool %6 = s.len == 0;
      const char[] %7;
      if (%6) { %7 = (const char[]){.ptr = c"", .len = 0}; } else { %7 = s; }
      t = %7;
    }
    |}]

(* Each `volatile` below is one access of the program. *)
let%expect_test "volatile" =
  show
    {|type S = struct { int a; int[4] c; };
      int f(volatile int* p, volatile S* s, volatile int* volatile* q, int n) {
        *p;
        *p = 1;
        *p += *p;
        (*p)++;
        n = ++*p;
        n = n + *p * n;
        n = *p > 0 && *p < 5 ? *p : 3;
        while (*p != 0) {}
        s.c[n]--;
        S copy = *s;
        volatile int x = 1;
        return **q + x + copy.a;
      }|};
  [%expect
    {|
    type S = struct { int; int[4]; };

    int f(volatile int* p, volatile S* s, volatile int* volatile* q, int n) {
      int %4 = read volatile *p;
      write volatile *p = 1;
      int %6 = read volatile *p;
      int %5 = read volatile *p;
      int %7 = %6 + %5;
      write volatile *p = %7;
      int %8 = read volatile *p;
      int %9 = %8 + 1;
      write volatile *p = %9;
      int %10 = read volatile *p;
      int %11 = %10 + 1;
      write volatile *p = %11;
      n = %11;
      int %12 = read volatile *p;
      int %13 = %12 * n;
      n = n + %13;
      int %14 = read volatile *p;
      bool %16 = %14 > 0;
      bool %17;
      if (%16) {
        int %15 = read volatile *p;
        %17 = %15 < 5;
      } else {
        %17 = false;
      }
      int %19;
      if (%17) {
        int %18 = read volatile *p;
        %19 = %18;
      } else {
        %19 = 3;
      }
      n = %19;
      l20: loop {
        int %22 = read volatile *p;
        bool %23 = %22 != 0;
        if (%23) {} else { break l20; }
      }
      unsigned long %24 = #check_index(n, 4);
      int %25 = read volatile s->c[%24];
      int %26 = %25 - 1;
      write volatile s->c[%24] = %26;
      S copy;
      S %28 = read volatile *s;
      copy = %28;
      volatile int x;
      write volatile x = 1;
      volatile int* %30 = read volatile *q;
      int %31 = read volatile *%30;
      int %32 = read volatile x;
      int %33 = %31 + %32;
      int %34 = %33 + copy.a;
      return %34;
    }
    |}]

let%expect_test "what is deferred is at each exit, after the value" =
  show
    {|
    int f(int a) {
        defer a = f(1);
        defer { int b = a; f(b); }
        if (a > 0) return a;
        while (a < 0) { defer a++; if (a == -2) continue; if (a == -3) break; }
        return 3;
    }
    void g() { defer f(1); }
    |};
  [%expect
    {|
    int f(int a) {
      bool %2 = a > 0;
      if (%2) {
        int %5 = a;
        {
          int b%3;
          b%3 = a;
          f(b%3);
        }
        int %4 = f(1);
        a = %4;
        return %5;
      }
      l6: loop {
        bool %8 = a < 0;
        if (%8) {} else { break l6; }
        l7: {
          bool %10 = a == -2;
          if (%10) {
            a = a + 1;
            break l7;
          }
          bool %12 = a == -3;
          if (%12) {
            a = a + 1;
            break l6;
          }
          a = a + 1;
        }
      }
      {
        int b%13;
        b%13 = a;
        f(b%13);
      }
      int %14 = f(1);
      a = %14;
      return 3;
    }

    void g() {
      f(1);
    }
    |}]

let%expect_test "a block is kept if a variable in it would last longer" =
  show
    "void f(int n) { { f(1); } { int a = n; f(a); } if (n) { { int b = n; \
     f(b); } } { int c = n; { f(c); } } }";
  [%expect
    {|
    void f(int n) {
      f(1);
      {
        int a;
        a = n;
        f(a);
      }
      bool %3 = n != 0;
      if (%3) {
        int b;
        b = n;
        f(b);
      }
      int c;
      c = n;
      f(c);
    }
    |}]

let%expect_test "only names that are used twice are numbered" =
  show
    "int g = 1; void f(int x, int n) { { int x = n; f(x, n); } int g = x; f(g, \
     n); }";
  [%expect
    {|
    int g = 1;

    void f(int x%0, int n) {
      {
        int x%2;
        x%2 = n;
        f(x%2, n);
      }
      int g%3;
      g%3 = x%0;
      f(g%3, n);
    }
    |}]

let%expect_test
    "what is part of an expression is in parentheses if it has to be" =
  show
    "type S = struct { int a; int[2][3] m; }; int f(S* s, int a, int b) { if \
     (a < 0) return -a * (b + 1); else if (!(a < b)) return ~(a + b); else { \
     (*s).a = s.m[1][a]; return (int)(long)a; } }";
  [%expect
    {|
    type S = struct { int; int[2][3]; };

    int f(S* s, int a, int b) {
      bool %4 = a < 0;
      if (%4) {
        int %5 = 0 - a;
        int %6 = b + 1;
        int %7 = %5 * %6;
        return %7;
      }
      bool %8 = a < b;
      bool %9 = !%8;
      if (%9) {
        int %10 = a + b;
        int %11 = ~%10;
        return %11;
      } else {
        unsigned long %12 = #check_index(1, 2);
        unsigned long %13 = #check_index(a, 3);
        s->a = s->m[%12][%13];
        long %14 = (long)a;
        int %15 = (int)%14;
        return %15;
      }
    }
    |}]

let%expect_test "types" =
  show
    "type S = struct { int a; unsigned b : 3; int : 2; }; type U = union { S \
     s; long n; }; type E = enum union { void none; U u; S*[2][] both; }; int \
     f(E e) { switch (e) { case .none: return 0; case .u(u): return u.s.a; \
     case .both(b): return 2; } }";
  [%expect
    {|
    type S = struct { int; unsigned int : 3; int _ : 2; };
    type U = union { S; long; };
    type E = enum union : int { void; U; S*[2][]; };

    int f(E e) {
      l1: {
        l5: {
          l3: {
            l2: {
              l7: {
                switch (#tag(e)) {
                  case 0: break l2;
                  case 1: break l3;
                  case 2: break l5;
                  default: break l7;
                }
              }
              #fail "no case";
            }
            return 0;
          }
          {
            U u = e.u;
            return u.s.a;
          }
        }
        {
          S*[2][] b = e.both;
          return 2;
        }
      }
    }
    |}]

let%expect_test "an arrow is one dereference" =
  show
    "type S = struct { int a; S*? next; S*[2] both; }; int f(S* p, S** q) { \
     (*p).a = (**q).a; return p.next!.next!.a + p.both[1].a; }";
  [%expect
    {|
    type S = struct { int; S*; S*[2]; };

    int f(S* p, S** q) {
      p->a = (*q)->a;
      S* %2 = p->next!;
      S* %3 = %2->next!;
      unsigned long %4 = #check_index(1, 2);
      int %5 = %3->a + p->both[%4]->a;
      return %5;
    }
    |}]

(* Each statement with no others in it, and the source that it was made from. *)
let show_spans src =
  let { Front_end.interface; typed } = Front_end.check src in
  let file = Path.of_string "main.clm" in
  let core =
    Lower.run ~symbols:(Front_end.symbols typed) ~interface ~file ~text:src
      typed
  in
  let rec show_stmt ({ kind; span } as stmt : Core.stmt) =
    match kind with
    | If { then_; else_; _ } -> List.iter show_stmt (then_ @ else_)
    | Loop { body; _ } | Labeled (_, body) | Block body ->
        List.iter show_stmt body
    | Declare _ | Assign _ | Read_volatile _ | Write_volatile _ | Call _
    | Break _ | Switch _ | Fail _ | Return _ ->
        Format.printf "%a  <-  %s@." Core_text.pp_stmt stmt
          (Source.Span.text src span)
  in
  List.iter
    (fun ({ body; span; _ } : Core.fn) ->
      Format.printf "%s:@." (Source.Span.text src span);
      List.iter show_stmt body)
    core.functions

let%expect_test "each expression has a span of its own" =
  show_spans
    "int f(int a) { if (a == f(a + 1)) { return 1; } int b = f(2) + 3; return \
     b; }";
  [%expect
    {|
    f:
    int %4 = a%0;  <-  a == f(a + 1)
    int %2 = a%0 + 1;  <-  a + 1
    int %3 = f#0(%2);  <-  f(a + 1)
    bool %5 = %4 == %3;  <-  a == f(a + 1)
    return 1;  <-  return 1;
    int b%6;  <-  b = f(2) + 3
    int %7 = f#0(2);  <-  f(2)
    b%6 = %7 + 3;  <-  b = f(2) + 3
    return b%6;  <-  return b;
    |}]

let%expect_test "a comparison that is converted to a number" =
  show_spans "int f(int a) { return f(a < 1) + 2; }";
  [%expect
    {|
    f:
    bool %1 = a%0 < 1;  <-  a < 1
    int %2 = (int)%1;  <-  a < 1
    int %3 = f#0(%2);  <-  f(a < 1)
    int %4 = %3 + 2;  <-  f(a < 1) + 2
    return %4;  <-  return f(a < 1) + 2;
    |}]

let%expect_test "each copy of a deferred statement has the same span" =
  show_spans "void g() {} void f(bool a) { defer g(); if (a) return; g(); }";
  [%expect
    {|
    g:
    f:
    g#0();  <-  g()
    return;  <-  return;
    g#0();  <-  g()
    g#0();  <-  g()
    |}]

let%expect_test "what a loop is made of" =
  show_spans "void f(int n) { for (int i = 0; i < n; i++) { f(i); } }";
  [%expect
    {|
    f:
    int i%1;  <-  i = 0
    i%1 = 0;  <-  i = 0
    bool %4 = i%1 < n%0;  <-  i < n
    break l2;  <-  for (int i = 0; i < n; i++) { f(i); }
    f#0(i%1);  <-  f(i)
    i%1 = i%1 + 1;  <-  i++
    |}]

let%expect_test "no struct of a functor is in Core, before it is applied" =
  show
    {|module type Ord {
    type Key;
}

module pair(elem : Ord) {
    type Named = struct { elem::Key key; };
    int count(elem::Key key) {
        struct { elem::Key key; int count; } local = { key, 1 };
        return local.count;
    }
}

int f() { return 0; }
|};
  [%expect {|
    int f() {
      return 0;
    }
    |}]

let show_alone src name =
  let { Front_end.interface; typed } = Front_end.check src in
  let file = Path.of_string "main.clm" in
  let fn =
    List.find
      (fun (f : Typed.fn) -> Symbol.name f.symbol = name)
      typed.functions
  in
  let { Lower.fn; bodies; declared_const = _ } =
    Lower.function_alone ~symbols:(Front_end.symbols typed)
      ~value:(fun symbol -> Symbol.Map.find_opt symbol interface.values)
      ~structs:typed.structs
      ~is_usable:(fun _ -> true)
      ~file ~lines:(Source.Lines.of_text src) fn
  in
  (* The declarations of the structs whose bodies it has, from the module. *)
  let { Core.adts; _ } =
    Lower.run ~symbols:(Front_end.symbols typed) ~interface ~file ~text:src
      typed
  in
  let adts =
    Symbol.Body_id.Map.filter
      (fun id _ -> Symbol.Body_id.Map.mem id bodies)
      adts
  in
  Format.printf "%a" Core_text.pp
    {
      file;
      adts;
      declared = Symbol.Body_id.Map.empty;
      imports = [];
      headers = [];
      variables = [];
      functions = [ fn ];
    }

let%expect_test "a function lowered alone has the structs that it names" =
  show_alone
    {|
    type Point = struct { int x; int y; };
    type Line = struct { Point from; Point to; };
    type Unused = struct { long z; };
    int width(Line line) { return line.to.x - line.from.x; }
    int other(Unused u) { return 0; }
    |}
    "width";
  [%expect
    {|
    type Point = struct { int; int; };
    type Line = struct { Point; Point; };

    int width(Line line) {
      int %1 = line.to.x - line.from.x;
      return %1;
    }
    |}]
