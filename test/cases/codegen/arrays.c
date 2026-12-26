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
    return (struct clam_array3_int){{clam_0_n, clam_add_int(clam_0_n, 1, 1, 36), 2}};
}

int clam_arrays_element(struct clam_array3_int clam_1_xs, unsigned long clam_2_i) {
    return clam_1_xs.clam_0[clam_index_unsigned(clam_2_i, 3UL, 2, 45)];
}

int clam_arrays_fixed(struct clam_array3_int clam_3_xs) {
    return clam_3_xs.clam_0[clam_index_signed(2, 3UL, 3, 33)];
}

int clam_arrays_grid(struct clam_array2_array3_int clam_4_xs, int clam_5_i) {
    return clam_4_xs.clam_0[clam_index_signed(clam_5_i, 2UL, 4, 42)].clam_0[clam_index_signed(1, 3UL, 4, 45)];
}

