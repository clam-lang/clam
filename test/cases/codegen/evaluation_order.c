#include "clam.h"
static const char* clam_file = "evaluation_order.clm";

struct clam_array4_int;
struct clam_array4_int { int clam_0[4]; };
extern int clam_evaluation_order_next(int);
extern int clam_evaluation_order_calls(int);
extern int clam_evaluation_order_changed(int);
extern void clam_evaluation_order_place(struct clam_array4_int, int);

int clam_evaluation_order_next(int clam_0_n) {
    int clam_1_tmp = clam_add_int(clam_0_n, 1, 1, 28);
    return clam_1_tmp;
}

int clam_evaluation_order_calls(int clam_2_a) {
    int clam_3_tmp = clam_evaluation_order_next(clam_2_a);
    int clam_4_tmp = clam_evaluation_order_next(clam_2_a);
    int clam_5_tmp = clam_evaluation_order_next(clam_4_tmp);
    int clam_6_tmp = clam_sub_int(clam_3_tmp, clam_5_tmp, 3, 35);
    return clam_6_tmp;
}

int clam_evaluation_order_changed(int clam_7_a) {
    int clam_9_tmp = clam_7_a;
    int clam_8_tmp = clam_7_a;
    clam_7_a = clam_add_int(clam_8_tmp, 1, 4, 34);
    int clam_10_tmp = clam_add_int(clam_9_tmp, clam_8_tmp, 4, 31);
    return clam_10_tmp;
}

void clam_evaluation_order_place(struct clam_array4_int clam_11_xs, int clam_12_i) {
    unsigned long clam_13_tmp = clam_index_signed(clam_12_i, 4UL, 5, 34);
    int clam_14_tmp = clam_evaluation_order_next(clam_12_i);
    clam_11_xs.clam_0[clam_13_tmp] = clam_14_tmp;
}

