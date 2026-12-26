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
    import f#0: int(int)
    int f#0(int a.0)
      int tmp.2 = a.0
      int tmp.1 = a.0
      a.0 = (tmp.1 + 1)
      return (tmp.2 + tmp.1)
    |}]

let%expect_test "a value is not held when nothing follows it" =
  show "int f(int a) { return a++ + a; }";
  [%expect
    {|
    import f#0: int(int)
    int f#0(int a.0)
      int tmp.1 = a.0
      a.0 = (tmp.1 + 1)
      return (tmp.1 + a.0)
    |}]

let%expect_test "calls happen in order, each into a temporary" =
  show "int f(int a) { return f(f(1) + a) - f(2); }";
  [%expect
    {|
    import f#0: int(int)
    int f#0(int a.0)
      int tmp.3 = f#0(1)
      int tmp.2 = f#0((tmp.3 + a.0))
      int tmp.4 = tmp.2
      int tmp.1 = f#0(2)
      return (tmp.4 - tmp.1)
    |}]

let%expect_test "only an operand with effects needs a branch" =
  show
    "bool f(bool a, bool b) { return a && b; } bool g(bool a) { return a || \
     f(a, a); }";
  [%expect
    {|
    import f#0: bool(bool, bool)
    import g#1: bool(bool)
    bool f#0(bool a.0, bool b.1)
      return (a.0 ? b.1 : false)
    bool g#1(bool a.2)
      bool tmp.4
      if a.2
        tmp.4 = true
      else
        bool tmp.3 = f#0(a.2, a.2)
        tmp.4 = tmp.3
      return tmp.4
    |}]

let%expect_test "a condition is evaluated on each iteration" =
  show "void f(int n) { while (int m = n--; m > 1) { m = 0; } }";
  [%expect
    {|
    import f#0: void(int)
    void f#0(int n.0)
      int m.3
      loop L1
        int tmp.4 = n.0
        n.0 = (tmp.4 - 1)
        m.3 = tmp.4
        if (m.3 > 1)
        else
          break L1
        m.3 = 0
    |}]

let%expect_test "an int as a condition is compared with zero" =
  show "int f(int n) { if (n) return !n ? 1 : 2; else return 3; }";
  [%expect
    {|
    import f#0: int(int)
    int f#0(int n.0)
      if nonzero(n.0)
        return (!nonzero(n.0) ? 1 : 2)
      else
        return 3
    |}]

let%expect_test "compound assignment reads the variable first" =
  show "int x = 0; int f() { return 1; } void g() { x += f(); }";
  [%expect
    {|
    import x#0: int
    import f#1: int()
    import g#2: void()
    x#0 = 0
    int f#1()
      return 1
    void g#2()
      int tmp.1 = x#0
      int tmp.0 = f#1()
      x#0 = (tmp.1 + tmp.0)
    |}]

let%expect_test "a value that is not used" =
  show "void f(int n) { n; n / 0; f(n); n ? f(1) : f(2); }";
  [%expect
    {|
    error 21..22: this operation will fail at run time
    import f#0: void(int)
    void f#0(int n.0)
      discard (n.0 / 0)
      f#0(n.0)
      if nonzero(n.0)
        f#0(1)
      else
        f#0(2)
    |}]

let%expect_test "extern keeps the name" =
  show
    "extern int putchar(int c); extern int errno; int f() { return \
     putchar(errno); }";
  [%expect
    {|
    import extern:putchar: int(int)
    import extern:errno: int
    import f#2: int()
    int f#2()
      int tmp.0 = extern:putchar(extern:errno)
      return tmp.0
    |}]

let%expect_test "continue leaves the body, and the step still runs" =
  show
    "void f(int n) { for (int i = 0; i < n; i++) { if (i) continue; f(i); } }";
  [%expect
    {|
    import f#0: void(int)
    void f#0(int n.0)
      int i.1
      i.1 = 0
      loop L2
        if (i.1 < n.0)
        else
          break L2
        block L3
          if nonzero(i.1)
            break L3
          else
          f#0(i.1)
        int tmp.4 = i.1
        i.1 = (tmp.4 + 1)
    |}]

let%expect_test "do tests its condition after the body" =
  show "void f(int n) { do { if (n) break; } while (n--); }";
  [%expect
    {|
    import f#0: void(int)
    void f#0(int n.0)
      loop L1
        if nonzero(n.0)
          break L1
        else
        int tmp.3 = n.0
        n.0 = (tmp.3 - 1)
        if nonzero(tmp.3)
        else
          break L1
    |}]

let%expect_test "switch" =
  show
    "void f(int n) { switch (n) { case 1: case 2: f(1); [[fallthrough]]; \
     default: f(2); break; case 3: break; } }";
  [%expect
    {|
    import f#0: void(int)
    void f#0(int n.0)
      block L1
        block L4
          block L3
            block L2
              switch n.0
                1, 2: break L2
                3: break L4
                default: break L3
            f#0(1)
          f#0(2)
          break L1
        break L1
    |}]

let%expect_test "structs and pointers" =
  show
    "type A = struct { B*? next; int n; }; type B = struct { A a; bool b; }; \
     extern B g(); int f(B* p, void* v) { p.a.n = f(p, v); p.a.n += f(p, p); \
     *p = { .b = g().b, .a = { p, 1 } }; if (p.a.next) {} return p.a.n++; }";
  [%expect
    {|
    A {B*, int}
    B {A, bool}
    import extern:g: B()
    import f#3: int(B*, void*)
    int f#3(B* p.0, void* v.1)
      B* tmp.3 = p.0
      int tmp.2 = f#3(p.0, v.1)
      (*tmp.3).a.n = tmp.2
      B* tmp.4 = p.0
      int tmp.6 = (*tmp.4).a.n
      int tmp.5 = f#3(p.0, cast(void*, p.0))
      (*tmp.4).a.n = (tmp.6 + tmp.5)
      B* tmp.8 = p.0
      B tmp.7 = extern:g()
      (*tmp.8) = B{A{p.0, 1}, tmp.7.b}
      if nonzero((*p.0).a.next)
      else
      B* tmp.9 = p.0
      int tmp.10 = (*tmp.9).a.n
      (*tmp.9).a.n = (tmp.10 + 1)
      return tmp.10
    |}]

let%expect_test "elements are checked, and held when effects follow" =
  show
    "int g(int[] xs); void f(int[3] a, int[] xs, int* p, int i) { a[i] = xs[i] \
     + p[i]; a[i] = g(xs); a[g(xs)] += 1; xs[i++] = i; g({ 1, 2 }); g({}); }";
  [%expect
    {|
    error 4..5: `g` is declared but not defined
    import g#0: int(slice(int))
    import f#1: void(array(int, 3), slice(int), int*, int)
    void f#1(array(int, 3) a.0, slice(int) xs.1, int* p.2, int i.3)
      a.0[index(i.3, 3)] = (xs.1.ptr[index(i.3, xs.1.len)] + p.2[i.3])
      unsigned long tmp.5 = index(i.3, 3)
      int tmp.4 = g#0(xs.1)
      a.0[tmp.5] = tmp.4
      int tmp.6 = g#0(xs.1)
      unsigned long tmp.7 = index(tmp.6, 3)
      a.0[tmp.7] = (a.0[tmp.7] + 1)
      slice(int) tmp.9 = xs.1
      int tmp.8 = i.3
      i.3 = (tmp.8 + 1)
      tmp.9.ptr[index(tmp.8, tmp.9.len)] = i.3
      array(int, 2) tmp.11
      tmp.11 = array{1, 2}
      int tmp.10 = g#0(slice{&tmp.11[0], 2})
      int tmp.12 = g#0(slice{nothing, 0})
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
    import g#0: int(slice(int))
    import m#1: array(int, 3)()
    import f#2: void(array(int, 3), slice(slice(int)), long, bool)
    void f#2(array(int, 3) a.0, slice(slice(int)) xs.1, long i.2, bool c.3)
      slice(int) s.4
      s.4 = slice{&a.0[0], 3}
      unsigned long tmp.5 = slice_start(i.2, 3)
      s.4 = slice{&a.0[tmp.5], (3 - tmp.5)}
      slice(int) tmp.6 = xs.1.ptr[index(i.2, xs.1.len)]
      unsigned long tmp.7 = slice_end(i.2, tmp.6.len)
      s.4 = slice{&tmp.6.ptr[0], tmp.7}
      slice(int) tmp.10 = xs.1.ptr[index(0, xs.1.len)]
      long tmp.9 = i.2
      int tmp.8 = g#0(s.4)
      unsigned long tmp.11 = slice_end(tmp.8, tmp.10.len)
      unsigned long tmp.12 = slice_start(tmp.9, tmp.11)
      s.4 = slice{&tmp.10.ptr[tmp.12], (tmp.11 - tmp.12)}
      slice(int) tmp.14
      array(int, 1) tmp.13
      if c.3
        tmp.13 = array{1}
        tmp.14 = slice{&tmp.13[0], 1}
      else
        tmp.14 = slice{&a.0[0], 3}
      s.4 = tmp.14
      int tmp.17 = g#0(s.4)
      int tmp.18 = tmp.17
      array(int, 3) tmp.15 = m#1()
      array(int, 3) tmp.16 = tmp.15
      discard (tmp.18 + tmp.16[index(i.2, 3)])
    |}]

let%expect_test "string literals" =
  show
    {|extern int puts(const char* s); void f(const char[] s, int i) {
      puts(c"a"); f("ab", 1); "ab"[i]; const char[] t = s.len == 0 ? "" : s; }|};
  [%expect
    {|
    import extern:puts: int(char*)
    import f#1: void(slice(char), int)
    void f#1(slice(char) s.0, int i.1)
      int tmp.2 = extern:puts(text(97))
      f#1(slice{text(97, 98), 2}, 1)
      slice(char) tmp.3 = slice{text(97, 98), 2}
      discard tmp.3.ptr[index(i.1, tmp.3.len)]
      slice(char) t.4
      t.4 = ((s.0.len == 0) ? slice{text(), 0} : s.0)
    |}]

(* Each `volatile(...)` below is one access of the program. *)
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
    S {int, array(int, 4)}
    import f#1: int(int*, S*, int**, int)
    int f#1(int* p.0, S* s.1, int** q.2, int n.3)
      int tmp.4 = volatile((*p.0))
      volatile((*p.0)) = 1
      int* tmp.5 = p.0
      int tmp.6 = volatile((*tmp.5))
      int tmp.8 = tmp.6
      int tmp.7 = volatile((*p.0))
      volatile((*tmp.5)) = (tmp.8 + tmp.7)
      int* tmp.9 = p.0
      int tmp.10 = volatile((*tmp.9))
      volatile((*tmp.9)) = (tmp.10 + 1)
      int* tmp.11 = p.0
      int tmp.13 = volatile((*tmp.11))
      int tmp.12 = (tmp.13 + 1)
      volatile((*tmp.11)) = tmp.12
      n.3 = tmp.12
      int tmp.15 = n.3
      int tmp.14 = volatile((*p.0))
      n.3 = (tmp.15 + (tmp.14 * n.3))
      int tmp.18 = volatile((*p.0))
      bool tmp.19
      if (tmp.18 > 0)
        int tmp.17 = volatile((*p.0))
        tmp.19 = (tmp.17 < 5)
      else
        tmp.19 = false
      int tmp.20
      if tmp.19
        int tmp.16 = volatile((*p.0))
        tmp.20 = tmp.16
      else
        tmp.20 = 3
      n.3 = tmp.20
      loop L21
        int tmp.23 = volatile((*p.0))
        if (tmp.23 != 0)
        else
          break L21
      S* tmp.24 = s.1
      unsigned long tmp.25 = index(n.3, 4)
      int tmp.26 = volatile((*tmp.24).c[tmp.25])
      volatile((*tmp.24).c[tmp.25]) = (tmp.26 - 1)
      S copy.27
      S tmp.28 = volatile((*s.1))
      copy.27 = tmp.28
      int x.29
      volatile(x.29) = 1
      int* tmp.31 = volatile((*q.2))
      int tmp.32 = volatile((*tmp.31))
      int tmp.33 = tmp.32
      int tmp.30 = volatile(x.29)
      return ((tmp.33 + tmp.30) + copy.27.a)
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
    import f#0: int(int)
    import g#1: void()
    int f#0(int a.0)
      if (a.0 > 0)
        int tmp.4 = a.0
        block
          int b.1
          b.1 = a.0
          int tmp.2 = f#0(b.1)
        block
          int tmp.3 = f#0(1)
          a.0 = tmp.3
        return tmp.4
      else
      loop L5
        if (a.0 < 0)
        else
          break L5
        block L6
          block
            if (a.0 == -2)
              block
                int tmp.7 = a.0
                a.0 = (tmp.7 + 1)
              break L6
            else
            if (a.0 == -3)
              block
                int tmp.8 = a.0
                a.0 = (tmp.8 + 1)
              break L5
            else
            int tmp.9 = a.0
            a.0 = (tmp.9 + 1)
      block
        int b.10
        b.10 = a.0
        int tmp.11 = f#0(b.10)
      block
        int tmp.12 = f#0(1)
        a.0 = tmp.12
      return 3
    void g#1()
      int tmp.13 = f#0(1)
    |}]

let%expect_test "a block is kept if a variable in it would last longer" =
  show
    "void f(int n) { { f(1); } { int a = n; f(a); } if (n) { { int b = n; \
     f(b); } } { int c = n; { f(c); } } }";
  [%expect
    {|
    import f#0: void(int)
    void f#0(int n.0)
      f#0(1)
      block
        int a.1
        a.1 = n.0
        f#0(a.1)
      if nonzero(n.0)
        int b.2
        b.2 = n.0
        f#0(b.2)
      else
      int c.3
      c.3 = n.0
      f#0(c.3)
    |}]
