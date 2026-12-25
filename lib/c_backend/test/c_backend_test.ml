(* The whole C of one module, with what every module starts with. *)
let%expect_test "a module" =
  let src =
    {|extern int putchar(int c);
int count = -2147483647 - 1;
bool on = false;
int f(int int_, bool b) {
    while (count < 0) { if (b && !on) count += int_; else return ~int_; }
    putchar(b ? 1 : 2);
    return count << 1;
}|}
  in
  let { Front_end.interface; typed } = Front_end.check src in
  print_string
    (C_backend.emit (Lower.run ~interface ~file:"a\\\"b.c6" ~text:src typed));
  [%expect
    {|
    static const char c6_file[] = "a\\\"b.c6";
    [[noreturn]] extern void c6_fail(const char* file, int line, int column, const char* reason);

    #define C6_AT int line, int column
    #define C6_CHECK(condition, reason) \
        if (!(condition)) c6_fail(c6_file, line, column, reason)

    #define C6_EVERY(T, name) \
        static inline void c6_check_shift_##name(T b, C6_AT) { \
            C6_CHECK(b >= 0 && b < (T)(8 * sizeof(T)), "shift count out of range"); \
        } \
        static inline T c6_shr_##name(T a, T b, C6_AT) { \
            c6_check_shift_##name(b, line, column); \
            return a >> b; \
        }

    #define C6_CHECKED(T, name, op) \
        static inline T c6_##op##_##name(T a, T b, C6_AT) { \
            T result; \
            C6_CHECK(!__builtin_##op##_overflow(a, b, &result), "signed integer overflow"); \
            return result; \
        }
    #define C6_SIGNED(T, name, max) \
        C6_EVERY(T, name) \
        C6_CHECKED(T, name, add) \
        C6_CHECKED(T, name, sub) \
        C6_CHECKED(T, name, mul) \
        static inline void c6_check_division_##name(T a, T b, C6_AT) { \
            C6_CHECK(b != 0, "division by zero"); \
            C6_CHECK(a != -max - 1 || b != -1, "signed integer overflow"); \
        } \
        static inline T c6_div_##name(T a, T b, C6_AT) { \
            c6_check_division_##name(a, b, line, column); \
            return a / b; \
        } \
        static inline T c6_rem_##name(T a, T b, C6_AT) { \
            c6_check_division_##name(a, b, line, column); \
            return a % b; \
        } \
        static inline T c6_shl_##name(T a, T b, C6_AT) { \
            c6_check_shift_##name(b, line, column); \
            C6_CHECK(a >= 0, "left shift of a negative number"); \
            C6_CHECK(a <= max >> b, "signed integer overflow"); \
            return a << b; \
        }

    #define C6_WRAPPING(T, name, op, symbol) \
        static inline T c6_##op##_##name(T a, T b, C6_AT) { \
            return (T)((unsigned long long)a symbol b); \
        }
    #define C6_UNSIGNED(T, name) \
        C6_EVERY(T, name) \
        C6_WRAPPING(T, name, add, +) \
        C6_WRAPPING(T, name, sub, -) \
        C6_WRAPPING(T, name, mul, *) \
        static inline T c6_div_##name(T a, T b, C6_AT) { \
            C6_CHECK(b != 0, "division by zero"); \
            return a / b; \
        } \
        static inline T c6_rem_##name(T a, T b, C6_AT) { \
            C6_CHECK(b != 0, "division by zero"); \
            return a % b; \
        } \
        static inline T c6_shl_##name(T a, T b, C6_AT) { \
            c6_check_shift_##name(b, line, column); \
            return (T)((unsigned long long)a << b); \
        }

    #ifdef __CHAR_UNSIGNED__
    C6_UNSIGNED(char, char)
    #else
    C6_SIGNED(char, char, __SCHAR_MAX__)
    #endif
    C6_SIGNED(signed char, schar, __SCHAR_MAX__)
    C6_SIGNED(short, short, __SHRT_MAX__)
    C6_SIGNED(int, int, __INT_MAX__)
    C6_SIGNED(long, long, __LONG_MAX__)
    C6_SIGNED(long long, llong, __LONG_LONG_MAX__)
    C6_UNSIGNED(unsigned char, uchar)
    C6_UNSIGNED(unsigned short, ushort)
    C6_UNSIGNED(unsigned int, uint)
    C6_UNSIGNED(unsigned long, ulong)
    C6_UNSIGNED(unsigned long long, ullong)

    #define C6_FITS(condition) C6_CHECK(condition, "the operand of `#narrow` does not fit")
    static inline long long c6_narrow_signed(long long value, long long min, unsigned long long max, C6_AT) {
        C6_FITS(value >= min && (value < 0 || (unsigned long long)value <= max));
        return value;
    }
    static inline unsigned long long c6_narrow_unsigned(unsigned long long value, unsigned long long max, C6_AT) {
        C6_FITS(value <= max);
        return value;
    }

    static inline void* c6_present(const void* pointer, C6_AT) {
        C6_CHECK(pointer, "the operand of `!` is null");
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
                        c6_main_fad58de7_count = c6_add_int(c6_main_fad58de7_count, c6_0_int_, 5, 45);
                    } else {
                        return ((int)~c6_0_int_);
                    }
                }
            }
        }
        c6_end_2:;
        int c6_4_tmp = putchar((c6_1_b ? 1 : 2));
        return c6_shl_int(c6_main_fad58de7_count, 1, 7, 18);
    }
    |}]

(* What [emit] adds after the part that every module starts with. *)
let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  let c =
    C_backend.emit (Lower.run ~interface ~file:"main.c6" ~text:src typed)
  in
  let empty =
    C_backend.emit
      {
        file = "main.c6";
        structs = [];
        imports = [];
        variables = [];
        functions = [];
      }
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
