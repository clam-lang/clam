let show src =
  let { Front_end.values; typed } = Front_end.check src in
  Format.printf "%a" Core_text.pp (Lower.run ~values typed)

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
        int32 m.2
        int32 tmp.3 = n.0
        n.0 = (tmp.3 - 1)
        m.2 = tmp.3
        if (m.2 > 1)
        else
          break L1
        block
          m.2 = 0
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
  show "int x; int f() { return 1; } void g() { x += f(); }";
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

let%expect_test "main returns 0 at its end" =
  show "int main() {}";
  [%expect
    {|
    import main#0: int32()
    int32 main#0()
      return 0
    |}]
