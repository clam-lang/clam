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
    (C_backend.emit ~root:(Path.of_string "/")
       (Lower.run ~interface
          ~file:(Path.of_string "a\\\"b.clm")
          ~text:src typed));
  [%expect
    {|
    #include "clam.h"
    static const char* clam_file = "a\\\"b.clm";

    extern int clam_extern_putchar(int) CLAM_SYMBOL("putchar");
    extern int clam_main_fad58de7_count;
    extern bool clam_main_fad58de7_on;
    extern int clam_main_fad58de7_f(int, bool);
    int clam_main_fad58de7_count = (-2147483647 - 1);
    bool clam_main_fad58de7_on = false;

    int clam_main_fad58de7_f(int clam_0_int_, bool clam_1_b) {
        while (true) {
            bool clam_4_tmp = (clam_main_fad58de7_count < 0);
            if (clam_4_tmp) {
            } else {
                goto clam_end_2;
            }
            bool clam_6_tmp;
            if (clam_1_b) {
                clam_6_tmp = (!clam_main_fad58de7_on);
            } else {
                clam_6_tmp = false;
            }
            if (clam_6_tmp) {
                clam_main_fad58de7_count = clam_add_int(clam_main_fad58de7_count, clam_0_int_, 5, 45);
            } else {
                int clam_7_tmp = ((int)(~clam_0_int_));
                return clam_7_tmp;
            }
        }
        clam_end_2:;
        int clam_8_tmp;
        if (clam_1_b) {
            clam_8_tmp = 1;
        } else {
            clam_8_tmp = 2;
        }
        clam_extern_putchar(clam_8_tmp);
        int clam_9_tmp = clam_shl_int(clam_main_fad58de7_count, ((unsigned long long)1), 7, 18);
        return clam_9_tmp;
    }
    |}]

let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  let file = Path.of_string "main.clm" in
  let core = Lower.run ~interface ~file ~text:src typed in
  Core_check.run core |> Result.iter_error print_endline;
  C_backend.emit ~root:(Path.of_string "/") core |> print_string

let%expect_test "switch and continue" =
  show
    "void f(int n) { while (n) { switch (n) { case 1: case -2: continue; \
     default: n = 0; } n = 1; } }";
  [%expect
    {|
    #include "clam.h"
    static const char* clam_file = "main.clm";

    extern void clam_main_fad58de7_f(int);

    void clam_main_fad58de7_f(int clam_0_n) {
        while (true) {
            bool clam_3_tmp = (clam_0_n != 0);
            if (clam_3_tmp) {
            } else {
                goto clam_end_1;
            }
            switch (clam_0_n) {
                case 1: case (-2): goto clam_end_5;
                default: goto clam_end_6;
            }
            clam_end_5:;
            goto clam_end_2;
            clam_end_6:;
            clam_0_n = 0;
            clam_end_4:;
            clam_0_n = 1;
            clam_end_2:;
        }
        clam_end_1:;
    }
    |}]

let%expect_test "modules of one name in two places have different symbols" =
  let main path =
    Symbol.make (Symbol.Module_id.of_path (Path.of_string path)) ~index:0 "main"
  in
  print_string (C_backend.entry_point ~main:(main "/a/m") No_parameters);
  print_string (C_backend.entry_point ~main:(main "/b/m") No_parameters);
  print_string (C_backend.entry_point ~main:(main "/b/m") Arguments);
  [%expect
    {|
    int main(void) { return clam_m_e6f4e20d_main(); }

    int main(void) { return clam_m_75a66af8_main(); }

    int main(int argc, char** argv) { return clam_m_75a66af8_main((struct clam_slice_to_char){argv, (unsigned long)argc}); }
    |}]

let%expect_test "arrays and slices" =
  show
    "type P = struct { int[2] xs; P[] ps; }; int[*] a = { 1, 2 }; int[] b = a; \
     int[] c = { 3 }; int[] d = {}; int[2][1] e = {}; int f(P p, unsigned i) { \
     p.xs = { 1, 2 }; p.xs = {}; p.ps = {}; return p.xs[i] + b[1..][i]; }";
  [%expect
    {|
    #include "clam.h"
    static const char* clam_file = "main.clm";

    struct clam_array2_int;
    struct clam_slice_struct_main_fad58de7_P;
    struct clam_main_fad58de7_P;
    struct clam_array1_int;
    struct clam_slice_int;
    struct clam_array2_array1_int;
    struct clam_array2_int { int clam_0[2]; };
    struct clam_slice_struct_main_fad58de7_P { struct clam_main_fad58de7_P* clam_0; unsigned long clam_1; };
    struct clam_main_fad58de7_P { struct clam_array2_int clam_0; struct clam_slice_struct_main_fad58de7_P clam_1; };
    struct clam_array1_int { int clam_0[1]; };
    struct clam_slice_int { int* clam_0; unsigned long clam_1; };
    struct clam_array2_array1_int { struct clam_array1_int clam_0[2]; };
    extern struct clam_array1_int clam_main_fad58de7_0;
    extern struct clam_array2_int clam_main_fad58de7_a;
    extern struct clam_slice_int clam_main_fad58de7_b;
    extern struct clam_slice_int clam_main_fad58de7_c;
    extern struct clam_slice_int clam_main_fad58de7_d;
    extern struct clam_array2_array1_int clam_main_fad58de7_e;
    extern int clam_main_fad58de7_f(struct clam_main_fad58de7_P, unsigned int);
    struct clam_array1_int clam_main_fad58de7_0 = {{3}};
    struct clam_array2_int clam_main_fad58de7_a = {{1, 2}};
    struct clam_slice_int clam_main_fad58de7_b = {(&clam_main_fad58de7_a.clam_0[0UL]), 2UL};
    struct clam_slice_int clam_main_fad58de7_c = {(&clam_main_fad58de7_0.clam_0[0UL]), 1UL};
    struct clam_slice_int clam_main_fad58de7_d = {((int*)alignof(int)), 0UL};
    struct clam_array2_array1_int clam_main_fad58de7_e = {};

    int clam_main_fad58de7_f(struct clam_main_fad58de7_P clam_1_p, unsigned int clam_2_i) {
        clam_1_p.clam_0 = (struct clam_array2_int){{1, 2}};
        clam_1_p.clam_0 = (struct clam_array2_int){};
        struct clam_main_fad58de7_P* clam_3_tmp = ((struct clam_main_fad58de7_P*)alignof(struct clam_main_fad58de7_P));
        clam_1_p.clam_1 = (struct clam_slice_struct_main_fad58de7_P){clam_3_tmp, 0UL};
        unsigned long clam_4_tmp = clam_index_unsigned(clam_2_i, 2UL, 1, 199);
        unsigned long clam_5_tmp = clam_slice_start_signed(1, clam_main_fad58de7_b.clam_1, 1, 206);
        unsigned long clam_6_tmp = clam_sub_ulong(clam_main_fad58de7_b.clam_1, clam_5_tmp, 1, 206);
        int* clam_7_tmp = (&clam_main_fad58de7_b.clam_0[clam_5_tmp]);
        struct clam_slice_int clam_8_tmp = (struct clam_slice_int){clam_7_tmp, clam_6_tmp};
        unsigned long clam_9_tmp = clam_index_unsigned(clam_2_i, clam_8_tmp.clam_1, 1, 211);
        int clam_10_tmp = clam_add_int(clam_1_p.clam_0.clam_0[clam_4_tmp], clam_8_tmp.clam_0[clam_9_tmp], 1, 203);
        return clam_10_tmp;
    }
    |}]

let%expect_test "string literals" =
  show
    {|const char[] a = "a\"\n1?"; const char16_t[] b = u"é1"; const char* c = c"";
      void f(const char[] s) { f("x"); }|};
  [%expect
    {|
    #include "clam.h"
    static const char* clam_file = "main.clm";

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
        struct clam_slice_char clam_1_tmp = (struct clam_slice_char){((char*)"x"), 1UL};
        clam_main_fad58de7_f(clam_1_tmp);
    }
    |}]
