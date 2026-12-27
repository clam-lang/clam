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
            bool clam_5_tmp = (clam_2_i < clam_0_xs.clam_1);
            if (clam_5_tmp) {
            } else {
                goto clam_end_3;
            }
            unsigned long clam_6_tmp = clam_index_unsigned(clam_2_i, clam_0_xs.clam_1, 3, 52);
            clam_1_total = clam_add_int(clam_1_total, clam_0_xs.clam_0[clam_6_tmp], 3, 47);
            clam_2_i = clam_add_ulong(clam_2_i, 1UL, 3, 37);
        }
        clam_end_3:;
    }
    return clam_1_total;
}

int clam_slices_whole() {
    struct clam_array4_int clam_7_xs;
    clam_7_xs = (struct clam_array4_int){{1, 2, 3, 4}};
    int* clam_8_tmp = (&clam_7_xs.clam_0[0UL]);
    struct clam_slice_int clam_9_tmp = (struct clam_slice_int){clam_8_tmp, 4UL};
    int clam_10_tmp = clam_slices_sum(clam_9_tmp);
    unsigned long clam_11_tmp = clam_slice_end_signed(3, 4UL, 9, 28);
    unsigned long clam_12_tmp = clam_slice_start_signed(1, clam_11_tmp, 9, 28);
    unsigned long clam_13_tmp = clam_sub_ulong(clam_11_tmp, clam_12_tmp, 9, 28);
    int* clam_14_tmp = (&clam_7_xs.clam_0[clam_12_tmp]);
    struct clam_slice_int clam_15_tmp = (struct clam_slice_int){clam_14_tmp, clam_13_tmp};
    int clam_16_tmp = clam_slices_sum(clam_15_tmp);
    int clam_17_tmp = clam_add_int(clam_10_tmp, clam_16_tmp, 9, 20);
    unsigned long clam_18_tmp = clam_slice_start_signed(2, 4UL, 9, 44);
    unsigned long clam_19_tmp = clam_sub_ulong(4UL, clam_18_tmp, 9, 44);
    int* clam_20_tmp = (&clam_7_xs.clam_0[clam_18_tmp]);
    struct clam_slice_int clam_21_tmp = (struct clam_slice_int){clam_20_tmp, clam_19_tmp};
    int clam_22_tmp = clam_slices_sum(clam_21_tmp);
    int clam_23_tmp = clam_add_int(clam_17_tmp, clam_22_tmp, 9, 36);
    struct clam_array2_int clam_24_tmp;
    clam_24_tmp = (struct clam_array2_int){{5, 6}};
    int* clam_25_tmp = (&clam_24_tmp.clam_0[0UL]);
    struct clam_slice_int clam_26_tmp = (struct clam_slice_int){clam_25_tmp, 2UL};
    int clam_27_tmp = clam_slices_sum(clam_26_tmp);
    int clam_28_tmp = clam_add_int(clam_23_tmp, clam_27_tmp, 9, 51);
    return clam_28_tmp;
}

struct clam_slice_int clam_slices_none() {
    int* clam_29_tmp = ((int*)alignof(int));
    struct clam_slice_int clam_30_tmp = (struct clam_slice_int){clam_29_tmp, 0UL};
    return clam_30_tmp;
}

