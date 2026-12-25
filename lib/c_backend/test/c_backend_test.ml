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
    (C_backend.emit ~root:"/"
       (Lower.run ~interface ~file:"a\\\"b.clm" ~text:src typed));
  [%expect
    {|
    static const char clam_file[] = "a\\\"b.clm";
    [[noreturn]] extern void clam_fail(const char* file, int line, int column, const char* reason);

    /* A pointer to a function of any type, which a call converts back. */
    typedef void (*clam_function)();

    /* What a program declares `extern` has another name here than the symbol's, as
       a header can declare that too. */
    #define CLAM_TEXT(x) #x
    #define CLAM_PREFIX(x) CLAM_TEXT(x)
    #define CLAM_SYMBOL(name) __asm__(CLAM_PREFIX(__USER_LABEL_PREFIX__) name)

    #define CLAM_AT int line, int column
    #define CLAM_CHECK(condition, reason) \
        if (!(condition)) clam_fail(clam_file, line, column, reason)

    /* A negative count is converted to one that is too large. */
    #define CLAM_EVERY(T, name) \
        static inline void clam_check_shift_##name(unsigned long long b, CLAM_AT) { \
            CLAM_CHECK(b < 8 * sizeof(T), "shift count out of range"); \
        } \
        static inline T clam_shr_##name(T a, unsigned long long b, CLAM_AT) { \
            clam_check_shift_##name(b, line, column); \
            return a >> b; \
        }

    #define CLAM_CHECKED(T, name, op) \
        static inline T clam_##op##_##name(T a, T b, CLAM_AT) { \
            T result; \
            CLAM_CHECK(!__builtin_##op##_overflow(a, b, &result), "signed integer overflow"); \
            return result; \
        }
    #define CLAM_SIGNED(T, name, max) \
        CLAM_EVERY(T, name) \
        CLAM_CHECKED(T, name, add) \
        CLAM_CHECKED(T, name, sub) \
        CLAM_CHECKED(T, name, mul) \
        static inline void clam_check_division_##name(T a, T b, CLAM_AT) { \
            CLAM_CHECK(b != 0, "division by zero"); \
            CLAM_CHECK(a != -max - 1 || b != -1, "signed integer overflow"); \
        } \
        static inline T clam_div_##name(T a, T b, CLAM_AT) { \
            clam_check_division_##name(a, b, line, column); \
            return a / b; \
        } \
        static inline T clam_rem_##name(T a, T b, CLAM_AT) { \
            clam_check_division_##name(a, b, line, column); \
            return a % b; \
        } \
        static inline T clam_shl_##name(T a, unsigned long long b, CLAM_AT) { \
            clam_check_shift_##name(b, line, column); \
            CLAM_CHECK(a >= 0, "left shift of a negative number"); \
            CLAM_CHECK(a <= max >> b, "signed integer overflow"); \
            return a << b; \
        }

    #define CLAM_WRAPPING(T, name, op, symbol) \
        static inline T clam_##op##_##name(T a, T b, CLAM_AT) { \
            return (T)((unsigned long long)a symbol b); \
        }
    #define CLAM_UNSIGNED(T, name) \
        CLAM_EVERY(T, name) \
        CLAM_WRAPPING(T, name, add, +) \
        CLAM_WRAPPING(T, name, sub, -) \
        CLAM_WRAPPING(T, name, mul, *) \
        static inline T clam_div_##name(T a, T b, CLAM_AT) { \
            CLAM_CHECK(b != 0, "division by zero"); \
            return a / b; \
        } \
        static inline T clam_rem_##name(T a, T b, CLAM_AT) { \
            CLAM_CHECK(b != 0, "division by zero"); \
            return a % b; \
        } \
        static inline T clam_shl_##name(T a, unsigned long long b, CLAM_AT) { \
            clam_check_shift_##name(b, line, column); \
            return (T)((unsigned long long)a << b); \
        }

    CLAM_SIGNED(int, int, __INT_MAX__)
    CLAM_SIGNED(long, long, __LONG_MAX__)
    CLAM_SIGNED(long long, llong, __LONG_LONG_MAX__)
    CLAM_UNSIGNED(unsigned int, uint)
    CLAM_UNSIGNED(unsigned long, ulong)
    CLAM_UNSIGNED(unsigned long long, ullong)

    #define CLAM_STORED "the value does not fit in the bit-field"
    static inline long long clam_stored_signed(long long value, long long min, unsigned long long max, CLAM_AT) {
        CLAM_CHECK(value >= min && (value < 0 || (unsigned long long)value <= max), CLAM_STORED);
        return value;
    }
    static inline unsigned long long clam_stored_unsigned(unsigned long long value, unsigned long long max, CLAM_AT) {
        CLAM_CHECK(value <= max, CLAM_STORED);
        return value;
    }

    #define CLAM_TO_INTEGER(T, F, suffix) \
        static inline T clam_to_integer##suffix(F value, F above, F below, CLAM_AT) { \
            CLAM_CHECK(value > above && value < below, "the value does not fit in the integer type"); \
            return (T)value; \
        }
    CLAM_TO_INTEGER(long long, double, _signed)
    CLAM_TO_INTEGER(unsigned long long, double, _unsigned)
    CLAM_TO_INTEGER(long long, long double, _long_signed)
    CLAM_TO_INTEGER(unsigned long long, long double, _long_unsigned)

    #define CLAM_POSITION(name, condition, reason) \
        static inline unsigned long clam_##name##_unsigned(unsigned long long value, unsigned long limit, CLAM_AT) { \
            CLAM_CHECK(condition, reason); \
            return value; \
        } \
        static inline unsigned long clam_##name##_signed(long long value, unsigned long limit, CLAM_AT) { \
            CLAM_CHECK(value >= 0, reason); \
            return clam_##name##_unsigned(value, limit, line, column); \
        }
    CLAM_POSITION(index, value < limit, "index out of bounds")
    CLAM_POSITION(slice_end, value <= limit, "the end of the slice is out of bounds")
    CLAM_POSITION(slice_start, value <= limit, "the slice starts after its end")

    static inline void* clam_present(const void* pointer, CLAM_AT) {
        CLAM_CHECK(pointer, "the operand of `!` is null");
        return (void*)pointer;
    }

    extern int clam_extern_putchar(int) CLAM_SYMBOL("putchar");
    extern int clam_main_fad58de7_count;
    extern bool clam_main_fad58de7_on;
    extern int clam_main_fad58de7_f(int, bool);
    int clam_main_fad58de7_count = (-2147483647 - 1);
    bool clam_main_fad58de7_on = false;

    int clam_main_fad58de7_f(int clam_0_int_, bool clam_1_b) {
        while (true) {
            if ((clam_main_fad58de7_count < 0)) {
            } else {
                goto clam_end_2;
            }
            {
                {
                    if ((clam_1_b ? (!clam_main_fad58de7_on) : false)) {
                        clam_main_fad58de7_count = clam_add_int(clam_main_fad58de7_count, clam_0_int_, 5, 45);
                    } else {
                        return ((int)~clam_0_int_);
                    }
                }
            }
        }
        clam_end_2:;
        int clam_4_tmp = clam_extern_putchar((clam_1_b ? 1 : 2));
        return clam_shl_int(clam_main_fad58de7_count, 1, 7, 18);
    }
    |}]

(* What [emit] adds after the part that every module starts with. *)
let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  let c =
    C_backend.emit ~root:"/"
      (Lower.run ~interface ~file:"main.clm" ~text:src typed)
  in
  let empty =
    C_backend.emit ~root:"/"
      {
        file = "main.clm";
        structs = Symbol.Body_id.Map.empty;
        imports = [];
        headers = [];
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
    extern void clam_main_fad58de7_f(int);

    void clam_main_fad58de7_f(int clam_0_n) {
        while (true) {
            if ((clam_0_n != 0)) {
            } else {
                goto clam_end_1;
            }
            {
                {
                    {
                        {
                            {
                                switch (clam_0_n) {
                                    case 1: case (-2): goto clam_end_4;
                                    default: goto clam_end_5;
                                }
                            }
                            clam_end_4:;
                            {
                                goto clam_end_2;
                            }
                        }
                        clam_end_5:;
                        {
                            clam_0_n = 0;
                        }
                    }
                    clam_end_3:;
                    clam_0_n = 1;
                }
            }
            clam_end_2:;
        }
        clam_end_1:;
    }
    |}]

let%expect_test "modules of one name in two places have different symbols" =
  let main path = Symbol.make (Symbol.Module_id.of_path path) ~index:0 "main" in
  print_string (C_backend.entry_point ~main:(main "/a/m") No_parameters);
  print_string (C_backend.entry_point ~main:(main "/b/m") No_parameters);
  print_string (C_backend.entry_point ~main:(main "/b/m") Arguments);
  [%expect
    {|
    int main(void) { return clam_m_e6f4e20d_main(); }

    int main(void) { return clam_m_75a66af8_main(); }

    int main(int argc, char** argv) { return clam_m_75a66af8_main((struct clam_slice_to_char){argv, argc}); }
    |}]

let%expect_test "arrays and slices" =
  show
    "type P = struct { int[2] xs; P[] ps; }; int[*] a = { 1, 2 }; int[] b = a; \
     int[] c = { 3 }; int[] d = {}; int[2][1] e = {}; int f(P p, unsigned i) { \
     p.xs = { 1, 2 }; p.xs = {}; p.ps = {}; return p.xs[i] + b[1..][i]; }";
  [%expect
    {|
    struct clam_array2_int;
    struct clam_slice_struct_main_fad58de7_m9;
    struct clam_main_fad58de7_m9;
    struct clam_slice_int;
    struct clam_array1_int;
    struct clam_array2_array1_int;
    struct clam_array2_int { int clam_0[2]; };
    struct clam_slice_struct_main_fad58de7_m9 { struct clam_main_fad58de7_m9* clam_0; unsigned long clam_1; };
    struct clam_main_fad58de7_m9 { struct clam_array2_int clam_0; struct clam_slice_struct_main_fad58de7_m9 clam_1; };
    struct clam_slice_int { int* clam_0; unsigned long clam_1; };
    struct clam_array1_int { int clam_0[1]; };
    struct clam_array2_array1_int { struct clam_array1_int clam_0[2]; };
    extern struct clam_array2_int clam_main_fad58de7_a;
    extern struct clam_slice_int clam_main_fad58de7_b;
    extern struct clam_slice_int clam_main_fad58de7_c;
    extern struct clam_slice_int clam_main_fad58de7_d;
    extern struct clam_array2_array1_int clam_main_fad58de7_e;
    extern int clam_main_fad58de7_f(struct clam_main_fad58de7_m9, unsigned int);
    struct clam_array2_int clam_main_fad58de7_a = {{1, 2}};
    struct clam_slice_int clam_main_fad58de7_b = {(&clam_main_fad58de7_a.clam_0[0]), 2UL};
    struct clam_slice_int clam_main_fad58de7_c = {(int[]){3}, 1UL};
    struct clam_slice_int clam_main_fad58de7_d = {((int*)alignof(int)), 0UL};
    struct clam_array2_array1_int clam_main_fad58de7_e = {};

    int clam_main_fad58de7_f(struct clam_main_fad58de7_m9 clam_0_p, unsigned int clam_1_i) {
        clam_0_p.clam_0 = (struct clam_array2_int){{1, 2}};
        clam_0_p.clam_0 = (struct clam_array2_int){};
        clam_0_p.clam_1 = (struct clam_slice_struct_main_fad58de7_m9){((struct clam_main_fad58de7_m9*)alignof(struct clam_main_fad58de7_m9)), 0UL};
        int clam_4_tmp = clam_0_p.clam_0.clam_0[clam_index_unsigned(clam_1_i, 2UL, 1, 199)];
        unsigned long clam_2_tmp = clam_slice_start_signed(1, clam_main_fad58de7_b.clam_1, 1, 206);
        struct clam_slice_int clam_3_tmp = (struct clam_slice_int){(&clam_main_fad58de7_b.clam_0[clam_2_tmp]), clam_sub_ulong(clam_main_fad58de7_b.clam_1, clam_2_tmp, 1, 206)};
        return clam_add_int(clam_4_tmp, clam_3_tmp.clam_0[clam_index_unsigned(clam_1_i, clam_3_tmp.clam_1, 1, 211)], 1, 203);
    }
    |}]

let%expect_test "string literals" =
  show
    {|const char[] a = "a\"\n1?"; const char16_t[] b = u"é1"; const char* c = c"";
      void f(const char[] s) { f("x"); }|};
  [%expect
    {|
    struct clam_slice_char;
    struct clam_slice_ushort;
    struct clam_slice_char { char* clam_0; unsigned long clam_1; };
    struct clam_slice_ushort { unsigned short* clam_0; unsigned long clam_1; };
    extern struct clam_slice_char clam_main_fad58de7_a;
    extern struct clam_slice_ushort clam_main_fad58de7_b;
    extern char* clam_main_fad58de7_c;
    extern void clam_main_fad58de7_f(struct clam_slice_char);
    struct clam_slice_char clam_main_fad58de7_a = {((char*)"a\"\0121?"), 5UL};
    struct clam_slice_ushort clam_main_fad58de7_b = {((unsigned short*)u"" u"\xe9" u"\x31"), 2UL};
    char* clam_main_fad58de7_c = ((char*)"");

    void clam_main_fad58de7_f(struct clam_slice_char clam_0_s) {
        clam_main_fad58de7_f((struct clam_slice_char){((char*)"x"), 1UL});
    }
    |}]
