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

    /* A pointer to a function of any type, which a call converts back. */
    typedef void (*c6_function)();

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
    #define C6_IN_RANGE(name, reason) \
        static inline long long c6_##name##_signed(long long value, long long min, unsigned long long max, C6_AT) { \
            C6_CHECK(value >= min && (value < 0 || (unsigned long long)value <= max), reason); \
            return value; \
        } \
        static inline unsigned long long c6_##name##_unsigned(unsigned long long value, unsigned long long max, C6_AT) { \
            C6_CHECK(value <= max, reason); \
            return value; \
        }
    C6_IN_RANGE(narrow, "the operand of `#narrow` does not fit")
    C6_IN_RANGE(stored, "the value does not fit in the bit-field")

    #define C6_TO_INTEGER(T, F, suffix) \
        static inline T c6_trunc##suffix(F value, F above, F below, C6_AT) { \
            C6_CHECK(value > above && value < below, "the operand of `#trunc` does not fit"); \
            return (T)value; \
        } \
        static inline T c6_exact##suffix(F value, F above, F below, C6_AT) { \
            C6_FITS(value > above && value < below && (F)(T)value == value); \
            return (T)value; \
        }
    C6_TO_INTEGER(long long, double, _signed)
    C6_TO_INTEGER(unsigned long long, double, _unsigned)
    C6_TO_INTEGER(long long, long double, _long_signed)
    C6_TO_INTEGER(unsigned long long, long double, _long_unsigned)

    #define C6_POSITION(name, condition, reason) \
        static inline unsigned long c6_##name##_unsigned(unsigned long long value, unsigned long limit, C6_AT) { \
            C6_CHECK(condition, reason); \
            return value; \
        } \
        static inline unsigned long c6_##name##_signed(long long value, unsigned long limit, C6_AT) { \
            C6_CHECK(value >= 0, reason); \
            return c6_##name##_unsigned(value, limit, line, column); \
        }
    C6_POSITION(index, value < limit, "index out of bounds")
    C6_POSITION(slice_end, value <= limit, "the end of the slice is out of bounds")
    C6_POSITION(slice_start, value <= limit, "the slice starts after its end")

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
        structs = Symbol.Body_id.Map.empty;
        imports = [];
        wrappers = [];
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
  print_string (C_backend.entry_point ~main:(main "/a/m") No_parameters);
  print_string (C_backend.entry_point ~main:(main "/b/m") No_parameters);
  print_string (C_backend.entry_point ~main:(main "/b/m") Arguments);
  [%expect
    {|
    extern int c6_m_e6f4e20d_main();
    int main(void) { return c6_m_e6f4e20d_main(); }
    extern int c6_m_75a66af8_main();
    int main(void) { return c6_m_75a66af8_main(); }
    struct c6_slice_to_char { char** c6_0; unsigned long c6_1; };
    extern int c6_m_75a66af8_main(struct c6_slice_to_char);
    int main(int argc, char** argv) { return c6_m_75a66af8_main((struct c6_slice_to_char){argv, argc}); }
    |}]

let%expect_test "arrays and slices" =
  show
    "type P = struct { int[2] xs; P[] ps; }; int[*] a = { 1, 2 }; int[] b = a; \
     int[] c = { 3 }; int[] d = {}; int[2][1] e = {}; int f(P p, unsigned i) { \
     p.xs = { 1, 2 }; p.xs = {}; p.ps = {}; return p.xs[i] + b[1..][i]; }";
  [%expect
    {|
    struct c6_array2_int;
    struct c6_slice_struct_main_fad58de7_m9;
    struct c6_main_fad58de7_m9;
    struct c6_slice_int;
    struct c6_array1_int;
    struct c6_array2_array1_int;
    struct c6_array2_int { int c6_0[2]; };
    struct c6_slice_struct_main_fad58de7_m9 { struct c6_main_fad58de7_m9* c6_0; unsigned long c6_1; };
    struct c6_main_fad58de7_m9 { struct c6_array2_int c6_0; struct c6_slice_struct_main_fad58de7_m9 c6_1; };
    struct c6_slice_int { int* c6_0; unsigned long c6_1; };
    struct c6_array1_int { int c6_0[1]; };
    struct c6_array2_array1_int { struct c6_array1_int c6_0[2]; };
    extern struct c6_array2_int c6_main_fad58de7_a;
    extern struct c6_slice_int c6_main_fad58de7_b;
    extern struct c6_slice_int c6_main_fad58de7_c;
    extern struct c6_slice_int c6_main_fad58de7_d;
    extern struct c6_array2_array1_int c6_main_fad58de7_e;
    extern int c6_main_fad58de7_f(struct c6_main_fad58de7_m9, unsigned int);
    struct c6_array2_int c6_main_fad58de7_a = {{1, 2}};
    struct c6_slice_int c6_main_fad58de7_b = {(&c6_main_fad58de7_a.c6_0[0]), 2UL};
    struct c6_slice_int c6_main_fad58de7_c = {(int[]){3}, 1UL};
    struct c6_slice_int c6_main_fad58de7_d = {((int*)alignof(int)), 0UL};
    struct c6_array2_array1_int c6_main_fad58de7_e = {};

    int c6_main_fad58de7_f(struct c6_main_fad58de7_m9 c6_0_p, unsigned int c6_1_i) {
        c6_0_p.c6_0 = (struct c6_array2_int){{1, 2}};
        c6_0_p.c6_0 = (struct c6_array2_int){};
        c6_0_p.c6_1 = (struct c6_slice_struct_main_fad58de7_m9){((struct c6_main_fad58de7_m9*)alignof(struct c6_main_fad58de7_m9)), 0UL};
        int c6_4_tmp = c6_0_p.c6_0.c6_0[c6_index_unsigned(c6_1_i, 2UL, 1, 199)];
        unsigned long c6_2_tmp = c6_slice_start_signed(1, c6_main_fad58de7_b.c6_1, 1, 206);
        struct c6_slice_int c6_3_tmp = (struct c6_slice_int){(&c6_main_fad58de7_b.c6_0[c6_2_tmp]), c6_sub_ulong(c6_main_fad58de7_b.c6_1, c6_2_tmp, 1, 206)};
        return c6_add_int(c6_4_tmp, c6_3_tmp.c6_0[c6_index_unsigned(c6_1_i, c6_3_tmp.c6_1, 1, 211)], 1, 203);
    }
    |}]

let%expect_test "string literals" =
  show
    {|const char[] a = "a\"\n1?"; const char16_t[] b = u"é1"; const char* c = c"";
      void f(const char[] s) { f("x"); }|};
  [%expect
    {|
    struct c6_slice_char;
    struct c6_slice_ushort;
    struct c6_slice_char { char* c6_0; unsigned long c6_1; };
    struct c6_slice_ushort { unsigned short* c6_0; unsigned long c6_1; };
    extern struct c6_slice_char c6_main_fad58de7_a;
    extern struct c6_slice_ushort c6_main_fad58de7_b;
    extern char* c6_main_fad58de7_c;
    extern void c6_main_fad58de7_f(struct c6_slice_char);
    struct c6_slice_char c6_main_fad58de7_a = {((char*)"a\"\0121?"), 5UL};
    struct c6_slice_ushort c6_main_fad58de7_b = {((unsigned short*)u"" u"\xe9" u"\x31"), 2UL};
    char* c6_main_fad58de7_c = ((char*)"");

    void c6_main_fad58de7_f(struct c6_slice_char c6_0_s) {
        c6_main_fad58de7_f((struct c6_slice_char){((char*)"x"), 1UL});
    }
    |}]
