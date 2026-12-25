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

let show src =
  let { Front_end.interface; typed } = Front_end.check src in
  Lower.run ~interface ~file:(Path.of_string "main.clm") ~text:src typed
  |> C_backend.emit ~root:(Path.of_string "/")
  |> print_string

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

    int main(int argc, char** argv) { return clam_m_75a66af8_main((struct clam_slice_to_char){argv, argc}); }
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
    struct clam_slice_int;
    struct clam_array1_int;
    struct clam_array2_array1_int;
    struct clam_array2_int { int clam_0[2]; };
    struct clam_slice_struct_main_fad58de7_P { struct clam_main_fad58de7_P* clam_0; unsigned long clam_1; };
    struct clam_main_fad58de7_P { struct clam_array2_int clam_0; struct clam_slice_struct_main_fad58de7_P clam_1; };
    struct clam_slice_int { int* clam_0; unsigned long clam_1; };
    struct clam_array1_int { int clam_0[1]; };
    struct clam_array2_array1_int { struct clam_array1_int clam_0[2]; };
    extern struct clam_array2_int clam_main_fad58de7_a;
    extern struct clam_slice_int clam_main_fad58de7_b;
    extern struct clam_slice_int clam_main_fad58de7_c;
    extern struct clam_slice_int clam_main_fad58de7_d;
    extern struct clam_array2_array1_int clam_main_fad58de7_e;
    extern int clam_main_fad58de7_f(struct clam_main_fad58de7_P, unsigned int);
    struct clam_array2_int clam_main_fad58de7_a = {{1, 2}};
    struct clam_slice_int clam_main_fad58de7_b = {(&clam_main_fad58de7_a.clam_0[0]), 2UL};
    struct clam_slice_int clam_main_fad58de7_c = {(int[]){3}, 1UL};
    struct clam_slice_int clam_main_fad58de7_d = {((int*)alignof(int)), 0UL};
    struct clam_array2_array1_int clam_main_fad58de7_e = {};

    int clam_main_fad58de7_f(struct clam_main_fad58de7_P clam_0_p, unsigned int clam_1_i) {
        clam_0_p.clam_0 = (struct clam_array2_int){{1, 2}};
        clam_0_p.clam_0 = (struct clam_array2_int){};
        clam_0_p.clam_1 = (struct clam_slice_struct_main_fad58de7_P){((struct clam_main_fad58de7_P*)alignof(struct clam_main_fad58de7_P)), 0UL};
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
        clam_main_fad58de7_f((struct clam_slice_char){((char*)"x"), 1UL});
    }
    |}]
