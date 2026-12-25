(* The whole C of one module, with what every module starts with. *)
let%expect_test "a module" =
  let { Front_end.interface; typed } =
    Front_end.check
      {|extern int putchar(int c);
int count = -2147483647 - 1;
bool on = false;
int f(int int_, bool b) {
    while (count < 0) { if (b && !on) count += int_; else return ~int_; }
    putchar(b ? 1 : 2);
    return count << 1;
}|}
  in
  print_string (C_backend.emit (Lower.run ~interface typed));
  [%expect
    {|
    [[noreturn]] extern void c6_fail(const char* reason);

    #define C6_CHECKED(name, builtin) \
        static inline int name(int a, int b) { \
            int result; \
            if (builtin(a, b, &result)) c6_fail("signed integer overflow"); \
            return result; \
        }
    C6_CHECKED(c6_add, __builtin_sadd_overflow)
    C6_CHECKED(c6_sub, __builtin_ssub_overflow)
    C6_CHECKED(c6_mul, __builtin_smul_overflow)

    static inline void c6_check_division(int a, int b) {
        if (b == 0) c6_fail("division by zero");
        if (a == -2147483647 - 1 && b == -1) c6_fail("signed integer overflow");
    }
    static inline int c6_div(int a, int b) { c6_check_division(a, b); return a / b; }
    static inline int c6_rem(int a, int b) { c6_check_division(a, b); return a % b; }

    static inline void c6_check_shift(int b) {
        if (b < 0 || b > 31) c6_fail("shift count out of range");
    }
    static inline int c6_shl(int a, int b) {
        c6_check_shift(b);
        if (a < 0) c6_fail("left shift of a negative number");
        if (a > 2147483647 >> b) c6_fail("signed integer overflow");
        return a << b;
    }
    static inline int c6_shr(int a, int b) { c6_check_shift(b); return a >> b; }

    static inline void* c6_present(const void* pointer) {
        if (!pointer) c6_fail("the operand of `!` is null");
        return (void*)pointer;
    }

    extern int putchar(int);
    extern int c6_main_fad58de7_count;
    extern bool c6_main_fad58de7_on;
    extern int c6_main_fad58de7_f(int, bool);
    int c6_main_fad58de7_count = (-2147483647 - 1);
    bool c6_main_fad58de7_on = false;

    int c6_main_fad58de7_f(int c6_0_int_, bool c6_1_b) {
        while (true) {
            if ((c6_main_fad58de7_count < 0)) {
            } else {
                goto c6_end_2;
            }
            {
                {
                    if ((c6_1_b ? (!c6_main_fad58de7_on) : false)) {
                        c6_main_fad58de7_count = c6_add(c6_main_fad58de7_count, c6_0_int_);
                    } else {
                        return (~c6_0_int_);
                    }
                }
            }
        }
        c6_end_2:;
        int c6_4_tmp = putchar((c6_1_b ? 1 : 2));
        return c6_shl(c6_main_fad58de7_count, 1);
    }
    |}]

(* What [emit] adds after the part that every module starts with. *)
let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  let c = C_backend.emit (Lower.run ~interface typed) in
  let empty =
    C_backend.emit
      { structs = []; imports = []; variables = []; functions = [] }
  in
  print_string (String.drop (String.length (String.trim empty)) c)

let%expect_test "switch and continue" =
  show
    "void f(int n) { while (n) { switch (n) { case 1: case -2: continue; \
     default: n = 0; } n = 1; } }";
  [%expect
    {|
    extern void c6_main_fad58de7_f(int);

    void c6_main_fad58de7_f(int c6_0_n) {
        while (true) {
            if ((c6_0_n != 0)) {
            } else {
                goto c6_end_1;
            }
            {
                {
                    {
                        {
                            {
                                switch (c6_0_n) {
                                    case 1: case (-2): goto c6_end_4;
                                    default: goto c6_end_5;
                                }
                            }
                            c6_end_4:;
                            {
                                goto c6_end_2;
                            }
                            goto c6_end_3;
                        }
                        c6_end_5:;
                        {
                            c6_0_n = 0;
                        }
                        goto c6_end_3;
                    }
                    c6_end_3:;
                    c6_0_n = 1;
                }
            }
            c6_end_2:;
        }
        c6_end_1:;
    }
    |}]

let%expect_test "modules of one name in two places have different symbols" =
  let main path = Symbol.make (Symbol.Module_id.of_path path) ~index:0 "main" in
  print_string (C_backend.entry_point ~main:(main "/a/m"));
  print_string (C_backend.entry_point ~main:(main "/b/m"));
  [%expect
    {|
    extern int c6_m_e6f4e20d_main();
    int main(void) { return c6_m_e6f4e20d_main(); }
    extern int c6_m_75a66af8_main();
    int main(void) { return c6_m_75a66af8_main(); }
    |}]
