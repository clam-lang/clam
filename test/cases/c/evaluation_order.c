#include "clam.h"
static const char* clam_file = "evaluation_order.clm";

struct clam_array4_int;
struct clam_array4_int { int clam_0[4]; };
extern int clam_evaluation_order_next(int);
extern int clam_evaluation_order_calls(int);
extern int clam_evaluation_order_changed(int);
extern void clam_evaluation_order_place(struct clam_array4_int, int);

int clam_evaluation_order_next(int clam_0_n) {
    return clam_add_int(clam_0_n, 1, 1, 28);
}

int clam_evaluation_order_calls(int clam_1_a) {
    int clam_4_tmp = clam_evaluation_order_next(clam_1_a);
    int clam_5_tmp = clam_4_tmp;
    int clam_3_tmp = clam_evaluation_order_next(clam_1_a);
    int clam_2_tmp = clam_evaluation_order_next(clam_3_tmp);
    return clam_sub_int(clam_5_tmp, clam_2_tmp, 3, 35);
}

int clam_evaluation_order_changed(int clam_6_a) {
    int clam_8_tmp = clam_6_a;
    int clam_7_tmp = clam_6_a;
    clam_6_a = clam_add_int(clam_7_tmp, 1, 4, 34);
    return clam_add_int(clam_8_tmp, clam_7_tmp, 4, 31);
}

void clam_evaluation_order_place(struct clam_array4_int clam_9_xs, int clam_10_i) {
    unsigned long clam_12_tmp = clam_index_signed(clam_10_i, 4UL, 5, 34);
    int clam_11_tmp = clam_evaluation_order_next(clam_10_i);
    clam_9_xs.clam_0[clam_12_tmp] = clam_11_tmp;
}

