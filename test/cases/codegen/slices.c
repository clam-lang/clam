#include "clam.h"
static const char* clam_file = "slices.clm";

struct clam_slice_int;
struct clam_array4_int;
struct clam_array2_int;
struct clam_slice_int { int* clam_0; unsigned long clam_1; };
struct clam_array4_int { int clam_0[4]; };
struct clam_array2_int { int clam_0[2]; };
extern int clam_slices_sum(struct clam_slice_int);
extern int clam_slices_whole();
extern struct clam_slice_int clam_slices_none();

int clam_slices_sum(struct clam_slice_int clam_0_xs) {
    int clam_1_total;
    clam_1_total = 0;
    {
        unsigned long clam_2_i;
        clam_2_i = 0UL;
        while (true) {
            if ((clam_2_i < clam_0_xs.clam_1)) {
            } else {
                goto clam_end_3;
            }
            clam_1_total = clam_add_int(clam_1_total, clam_0_xs.clam_0[clam_index_unsigned(clam_2_i, clam_0_xs.clam_1, 3, 52)], 3, 47);
            unsigned long clam_5_tmp = clam_2_i;
            clam_2_i = clam_add_ulong(clam_5_tmp, 1UL, 3, 37);
        }
        clam_end_3:;
    }
    return clam_1_total;
}

int clam_slices_whole() {
    struct clam_array4_int clam_6_xs;
    clam_6_xs = (struct clam_array4_int){{1, 2, 3, 4}};
    int clam_14_tmp = clam_slices_sum((struct clam_slice_int){(&clam_6_xs.clam_0[0UL]), 4UL});
    int clam_15_tmp = clam_14_tmp;
    unsigned long clam_12_tmp = clam_slice_end_signed(3, 4UL, 9, 28);
    unsigned long clam_13_tmp = clam_slice_start_signed(1, clam_12_tmp, 9, 28);
    int clam_11_tmp = clam_slices_sum((struct clam_slice_int){(&clam_6_xs.clam_0[clam_13_tmp]), clam_sub_ulong(clam_12_tmp, clam_13_tmp, 9, 28)});
    int clam_16_tmp = clam_add_int(clam_15_tmp, clam_11_tmp, 9, 20);
    unsigned long clam_10_tmp = clam_slice_start_signed(2, 4UL, 9, 44);
    int clam_9_tmp = clam_slices_sum((struct clam_slice_int){(&clam_6_xs.clam_0[clam_10_tmp]), clam_sub_ulong(4UL, clam_10_tmp, 9, 44)});
    int clam_17_tmp = clam_add_int(clam_16_tmp, clam_9_tmp, 9, 36);
    struct clam_array2_int clam_8_tmp;
    clam_8_tmp = (struct clam_array2_int){{5, 6}};
    int clam_7_tmp = clam_slices_sum((struct clam_slice_int){(&clam_8_tmp.clam_0[0UL]), 2UL});
    return clam_add_int(clam_17_tmp, clam_7_tmp, 9, 51);
}

struct clam_slice_int clam_slices_none() {
    return (struct clam_slice_int){((int*)alignof(int)), 0UL};
}

