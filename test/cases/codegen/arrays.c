#include "clam.h"
static const char* clam_file = "arrays.clm";

struct clam_array3_int;
struct clam_array2_array3_int;
struct clam_array3_int { int clam_0[3]; };
struct clam_array2_array3_int { struct clam_array3_int clam_0[2]; };
extern struct clam_array3_int clam_arrays_made(int);
extern int clam_arrays_element(struct clam_array3_int, unsigned long);
extern int clam_arrays_fixed(struct clam_array3_int);
extern int clam_arrays_grid(struct clam_array2_array3_int, int);

struct clam_array3_int clam_arrays_made(int clam_0_n) {
    int clam_1_tmp = clam_add_int(clam_0_n, 1, 1, 36);
    struct clam_array3_int clam_2_tmp = (struct clam_array3_int){{clam_0_n, clam_1_tmp, 2}};
    return clam_2_tmp;
}

int clam_arrays_element(struct clam_array3_int clam_3_xs, unsigned long clam_4_i) {
    unsigned long clam_5_tmp = clam_index_unsigned(clam_4_i, 3UL, 2, 45);
    return clam_3_xs.clam_0[clam_5_tmp];
}

int clam_arrays_fixed(struct clam_array3_int clam_6_xs) {
    unsigned long clam_7_tmp = clam_index_signed(2, 3UL, 3, 33);
    return clam_6_xs.clam_0[clam_7_tmp];
}

int clam_arrays_grid(struct clam_array2_array3_int clam_8_xs, int clam_9_i) {
    unsigned long clam_10_tmp = clam_index_signed(clam_9_i, 2UL, 4, 42);
    unsigned long clam_11_tmp = clam_index_signed(1, 3UL, 4, 45);
    return clam_8_xs.clam_0[clam_10_tmp].clam_0[clam_11_tmp];
}

