#include "clam.h"
static const char* clam_file = "check_order.clm";

struct clam_slice_int;
struct clam_slice_int { int* clam_0; unsigned long clam_1; };
extern int clam_check_order_sum(struct clam_slice_int, unsigned long, struct clam_slice_int, unsigned long);
extern int clam_check_order_divide(int, int, struct clam_slice_int, unsigned long);
extern void clam_check_order_copy(struct clam_slice_int, unsigned long, struct clam_slice_int, unsigned long);

int clam_check_order_sum(struct clam_slice_int clam_0_a, unsigned long clam_1_i, struct clam_slice_int clam_2_b, unsigned long clam_3_j) {
    unsigned long clam_4_tmp = clam_index_unsigned(clam_1_i, clam_0_a.clam_1, 1, 57);
    unsigned long clam_5_tmp = clam_index_unsigned(clam_3_j, clam_2_b.clam_1, 1, 64);
    int clam_6_tmp = clam_add_int(clam_0_a.clam_0[clam_4_tmp], clam_2_b.clam_0[clam_5_tmp], 1, 61);
    return clam_6_tmp;
}

int clam_check_order_divide(int clam_7_x, int clam_8_y, struct clam_slice_int clam_9_b, unsigned long clam_10_j) {
    int clam_11_tmp = clam_div_int(clam_7_x, clam_8_y, 2, 56);
    unsigned long clam_12_tmp = clam_index_unsigned(clam_10_j, clam_9_b.clam_1, 2, 63);
    int clam_13_tmp = clam_add_int(clam_11_tmp, clam_9_b.clam_0[clam_12_tmp], 2, 60);
    return clam_13_tmp;
}

void clam_check_order_copy(struct clam_slice_int clam_14_a, unsigned long clam_15_i, struct clam_slice_int clam_16_b, unsigned long clam_17_j) {
    unsigned long clam_18_tmp = clam_index_unsigned(clam_15_i, clam_14_a.clam_1, 3, 52);
    unsigned long clam_19_tmp = clam_index_unsigned(clam_17_j, clam_16_b.clam_1, 3, 59);
    clam_14_a.clam_0[clam_18_tmp] = clam_16_b.clam_0[clam_19_tmp];
}

