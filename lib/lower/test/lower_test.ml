let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  let file = Path.of_string "main.clm" in
  let core = Lower.run ~interface ~file ~text:src typed in
  Core_check.run core |> Result.iter_error print_endline;
  Format.printf "%a" Core_text.pp core

let%expect_test "a value is held when a later operand has effects" =
  show "int f(int a) { return a + a++; }";
  [%expect
    {|
    int f(int a) {
      int %2 = a;
      int %1 = a;
      a = %1 + 1;
      return %2 + %1;
    }
    |}]

let%expect_test "a value is not held when nothing follows it" =
  show "int f(int a) { return a++ + a; }";
  [%expect
    {|
    int f(int a) {
      int %1 = a;
      a = %1 + 1;
      return %1 + a;
    }
    |}]

let%expect_test "calls happen in order, each into a temporary" =
  show "int f(int a) { return f(f(1) + a) - f(2); }";
  [%expect
    {|
    int f(int a) {
      int %3 = f(1);
      int %2 = f(%3 + a);
      int %4 = %2;
      int %1 = f(2);
      return %4 - %1;
    }
    |}]

let%expect_test "only an operand with effects needs a branch" =
  show
    "bool f(bool a, bool b) { return a && b; } bool g(bool a) { return a || \
     f(a, a); }";
  [%expect
    {|
    bool f(bool a, bool b) {
      return a ? b : false;
    }

    bool g(bool a) {
      bool %4;
      if (a) {
        %4 = true;
      } else {
        bool %3 = f(a, a);
        %4 = %3;
      }
      return %4;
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
        if (m > 1) {} else { break l1; }
        m = 0;
      }
    }
    |}]

let%expect_test "an int as a condition is compared with zero" =
  show "int f(int n) { if (n) return !n ? 1 : 2; else return 3; }";
  [%expect
    {|
    int f(int n) {
      if (n != 0) { return !(n != 0) ? 1 : 2; } else { return 3; }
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
      #discard(n / 0);
      f(n);
      if (n != 0) { f(1); } else { f(2); }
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
        if (i < n) {} else { break l2; }
        l3: {
          if (i != 0) { break l3; }
          f(i);
        }
        int %4 = i;
        i = %4 + 1;
      }
    }
    |}]

let%expect_test "do tests its condition after the body" =
  show "void f(int n) { do { if (n) break; } while (n--); }";
  [%expect
    {|
    void f(int n) {
      l1: loop {
        if (n != 0) { break l1; }
        int %3 = n;
        n = %3 - 1;
        if (%3 != 0) {} else { break l1; }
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
      B* %4 = p;
      int %6 = %4->a.n;
      int %5 = f(p, (void*)p);
      %4->a.n = %6 + %5;
      B* %8 = p;
      B %7 = extern::g();
      *%8 = (B){(A){p, 1}, %7.b};
      if (p->a.next != nullptr) {}
      B* %9 = p;
      int %10 = %9->a.n;
      %9->a.n = %10 + 1;
      return %10;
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
      a[#index(i, 3)] = xs.ptr[#index(i, xs.len)] + p[i];
      unsigned long %5 = #index(i, 3);
      int %4 = g(xs);
      a[%5] = %4;
      int %6 = g(xs);
      unsigned long %7 = #index(%6, 3);
      a[%7] = a[%7] + 1;
      int[] %9 = xs;
      int %8 = i;
      i = %8 + 1;
      %9.ptr[#index(%8, %9.len)] = i;
      int[2] %11;
      %11 = (int[2]){1, 2};
      int %10 = g((int[]){.ptr = &%11[0], .len = 2});
      int %12 = g((int[]){.ptr = #nothing, .len = 0});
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
      s = (int[]){.ptr = &a[0], .len = 3};
      unsigned long %5 = #slice_start(i, 3);
      s = (int[]){.ptr = &a[%5], .len = 3 - %5};
      int[] %6 = xs.ptr[#index(i, xs.len)];
      unsigned long %7 = #slice_end(i, %6.len);
      s = (int[]){.ptr = &%6.ptr[0], .len = %7};
      int[] %10 = xs.ptr[#index(0, xs.len)];
      long %9 = i;
      int %8 = g(s);
      unsigned long %11 = #slice_end(%8, %10.len);
      unsigned long %12 = #slice_start(%9, %11);
      s = (int[]){.ptr = &%10.ptr[%12], .len = %11 - %12};
      int[] %14;
      int[1] %13;
      if (c) {
        %13 = (int[1]){1};
        %14 = (int[]){.ptr = &%13[0], .len = 1};
      } else {
        %14 = (int[]){.ptr = &a[0], .len = 3};
      }
      s = %14;
      int %17 = g(s);
      int %18 = %17;
      int[3] %15 = m();
      int[3] %16 = %15;
      #discard(%18 + %16[#index(i, 3)]);
    }
    |}]

let%expect_test "string literals" =
  show
    {|extern int puts(const char* s); void f(const char[] s, int i) {
      puts(c"a"); f("ab", 1); "ab"[i]; const char[] t = s.len == 0 ? "" : s; }|};
  [%expect
    {|
    import int extern::puts(char*);

    void f(char[] s, int i) {
      int %2 = extern::puts(c"a");
      f((char[]){.ptr = c"ab", .len = 2}, 1);
      char[] %3 = (char[]){.ptr = c"ab", .len = 2};
      #discard(%3.ptr[#index(i, %3.len)]);
      char[] t;
      t = (s.len == 0) ? (char[]){.ptr = c"", .len = 0} : s;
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

    int f(int* p, S* s, int** q, int n) {
      int %4 = read volatile *p;
      write volatile *p = 1;
      int* %5 = p;
      int %6 = read volatile *%5;
      int %8 = %6;
      int %7 = read volatile *p;
      write volatile *%5 = %8 + %7;
      int* %9 = p;
      int %10 = read volatile *%9;
      write volatile *%9 = %10 + 1;
      int* %11 = p;
      int %13 = read volatile *%11;
      int %12 = %13 + 1;
      write volatile *%11 = %12;
      n = %12;
      int %15 = n;
      int %14 = read volatile *p;
      n = %15 + (%14 * n);
      int %18 = read volatile *p;
      bool %19;
      if (%18 > 0) {
        int %17 = read volatile *p;
        %19 = %17 < 5;
      } else {
        %19 = false;
      }
      int %20;
      if (%19) {
        int %16 = read volatile *p;
        %20 = %16;
      } else {
        %20 = 3;
      }
      n = %20;
      l21: loop {
        int %23 = read volatile *p;
        if (%23 != 0) {} else { break l21; }
      }
      S* %24 = s;
      unsigned long %25 = #index(n, 4);
      int %26 = read volatile %24->c[%25];
      write volatile %24->c[%25] = %26 - 1;
      S copy;
      S %28 = read volatile *s;
      copy = %28;
      int x;
      write volatile x = 1;
      int* %31 = read volatile *q;
      int %32 = read volatile *%31;
      int %33 = %32;
      int %30 = read volatile x;
      return (%33 + %30) + copy.a;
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
      if (a > 0) {
        int %4 = a;
        {
          int b%1;
          b%1 = a;
          int %2 = f(b%1);
        }
        {
          int %3 = f(1);
          a = %3;
        }
        return %4;
      }
      l5: loop {
        if (a < 0) {} else { break l5; }
        l6: {
          {
            if (a == -2) {
              {
                int %7 = a;
                a = %7 + 1;
              }
              break l6;
            }
            if (a == -3) {
              {
                int %8 = a;
                a = %8 + 1;
              }
              break l5;
            }
            int %9 = a;
            a = %9 + 1;
          }
        }
      }
      {
        int b%10;
        b%10 = a;
        int %11 = f(b%10);
      }
      {
        int %12 = f(1);
        a = %12;
      }
      return 3;
    }

    void g() {
      int %13 = f(1);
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
      if (n != 0) {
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
      if (a < 0) {
        return (0 - a) * (b + 1);
      } else if (!(a < b)) {
        return ~(a + b);
      } else {
        s->a = s->m[#index(1, 2)][#index(a, 3)];
        return (int)(long)a;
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
      return p->next!->next!->a + p->both[#index(1, 2)]->a;
    }
    |}]
