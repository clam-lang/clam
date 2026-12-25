let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  Format.printf "%a" Core_text.pp
    (Lower.run ~interface ~file:"main.c6" ~text:src typed)

let%expect_test "a value is held when a later operand has effects" =
  show "int f(int a) { return a + a++; }";
  [%expect
    {|
    import f#0: int32(int32)
    int32 f#0(int32 a.0)
      int32 tmp.2 = a.0
      int32 tmp.1 = a.0
      a.0 = (tmp.1 + 1)
      return (tmp.2 + tmp.1)
    |}]

let%expect_test "a value is not held when nothing follows it" =
  show "int f(int a) { return a++ + a; }";
  [%expect
    {|
    import f#0: int32(int32)
    int32 f#0(int32 a.0)
      int32 tmp.1 = a.0
      a.0 = (tmp.1 + 1)
      return (tmp.1 + a.0)
    |}]

let%expect_test "calls happen in order, each into a temporary" =
  show "int f(int a) { return f(f(1) + a) - f(2); }";
  [%expect
    {|
    import f#0: int32(int32)
    int32 f#0(int32 a.0)
      int32 tmp.3 = f#0(1)
      int32 tmp.2 = f#0((tmp.3 + a.0))
      int32 tmp.4 = tmp.2
      int32 tmp.1 = f#0(2)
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
    import f#0: void(int32)
    void f#0(int32 n.0)
      loop L1
        int32 m.3
        int32 tmp.4 = n.0
        n.0 = (tmp.4 - 1)
        m.3 = tmp.4
        if (m.3 > 1)
        else
          break L1
        block
          m.3 = 0
    |}]

let%expect_test "an int as a condition is compared with zero" =
  show "int f(int n) { if (n) return !n ? 1 : 2; else return 3; }";
  [%expect
    {|
    import f#0: int32(int32)
    int32 f#0(int32 n.0)
      block
        if nonzero(n.0)
          return (!nonzero(n.0) ? 1 : 2)
        else
          return 3
    |}]

let%expect_test "compound assignment reads the variable first" =
  show "int x = 0; int f() { return 1; } void g() { x += f(); }";
  [%expect
    {|
    import x#0: int32
    import f#1: int32()
    import g#2: void()
    x#0 = 0
    int32 f#1()
      return 1
    void g#2()
      int32 tmp.1 = x#0
      int32 tmp.0 = f#1()
      x#0 = (tmp.1 + tmp.0)
    |}]

let%expect_test "a value that is not used" =
  show "void f(int n) { n; n / 0; f(n); n ? f(1) : f(2); }";
  [%expect
    {|
    import f#0: void(int32)
    void f#0(int32 n.0)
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
    import extern:putchar: int32(int32)
    import extern:errno: int32
    import f#2: int32()
    int32 f#2()
      int32 tmp.0 = extern:putchar(extern:errno)
      return tmp.0
    |}]

let%expect_test "continue leaves the body, and the step still runs" =
  show
    "void f(int n) { for (int i = 0; i < n; i++) { if (i) continue; f(i); } }";
  [%expect
    {|
    import f#0: void(int32)
    void f#0(int32 n.0)
      block
        int32 i.1
        i.1 = 0
        loop L2
          if (i.1 < n.0)
          else
            break L2
          block L3
            block
              block
                if nonzero(i.1)
                  break L3
                else
              f#0(i.1)
          int32 tmp.4 = i.1
          i.1 = (tmp.4 + 1)
    |}]

let%expect_test "do tests its condition after the body" =
  show "void f(int n) { do { if (n) break; } while (n--); }";
  [%expect
    {|
    import f#0: void(int32)
    void f#0(int32 n.0)
      loop L1
        block
          block
            if nonzero(n.0)
              break L1
            else
        int32 tmp.3 = n.0
        n.0 = (tmp.3 - 1)
        if nonzero(tmp.3)
        else
          break L1
    |}]

let%expect_test "switch" =
  show
    "void f(int n) { switch (n) { case 1: case 2: f(1); fallthrough; default: \
     f(2); case 3: break; } }";
  [%expect
    {|
    import f#0: void(int32)
    void f#0(int32 n.0)
      block L1
        block L4
          block L3
            block L2
              switch n.0
                1, 2: break L2
                3: break L4
                default: break L3
            block
              f#0(1)
          block
            f#0(2)
          break L1
        block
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
    A {B*, int32}
    B {A, bool}
    import extern:g: B()
    import f#3: int32(B*, void*)
    int32 f#3(B* p.0, void* v.1)
      B* tmp.3 = p.0
      int32 tmp.2 = f#3(p.0, v.1)
      (*tmp.3).a.n = tmp.2
      B* tmp.4 = p.0
      int32 tmp.6 = (*tmp.4).a.n
      int32 tmp.5 = f#3(p.0, cast(void*, p.0))
      (*tmp.4).a.n = (tmp.6 + tmp.5)
      B* tmp.8 = p.0
      B tmp.7 = extern:g()
      (*tmp.8) = B{A{p.0, 1}, tmp.7.b}
      block
        if nonzero((*p.0).a.next)
          block
        else
      B* tmp.9 = p.0
      int32 tmp.10 = (*tmp.9).a.n
      (*tmp.9).a.n = (tmp.10 + 1)
      return tmp.10
    |}]

let%expect_test "main returns 0 at its end" =
  show "int main() {}";
  [%expect
    {|
    import main#0: int32()
    int32 main#0()
      return 0
    |}]
