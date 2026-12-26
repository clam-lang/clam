#include "clam.h"
static const char* clam_file = "slice_literal_in_step.clm";

struct clam_slice_int;
struct clam_array1_int;
struct clam_slice_int { int* clam_0; unsigned long clam_1; };
struct clam_array1_int { int clam_0[1]; };
extern int clam_slice_literal_in_step_sum();

int clam_slice_literal_in_step_sum() {
    int clam_0_total;
    clam_0_total = 0;
    struct clam_slice_int clam_1_s;
    struct clam_array1_int clam_2_tmp;
    clam_2_tmp = (struct clam_array1_int){{0}};
    int* clam_3_tmp = (&clam_2_tmp.clam_0[0UL]);
    clam_1_s = (struct clam_slice_int){clam_3_tmp, 1UL};
    {
        int clam_4_i;
        clam_4_i = 0;
        struct clam_array1_int clam_9_tmp;
        while (true) {
            bool clam_7_tmp = (clam_4_i < 3);
            if (clam_7_tmp) {
            } else {
                goto clam_end_5;
            }
            unsigned long clam_8_tmp = clam_index_signed(0, clam_1_s.clam_1, 5, 19);
            clam_0_total = clam_add_int(clam_0_total, clam_1_s.clam_0[clam_8_tmp], 5, 15);
            clam_4_i = clam_add_int(clam_4_i, 1, 4, 29);
            clam_9_tmp = (struct clam_array1_int){{clam_4_i}};
            int* clam_10_tmp = (&clam_9_tmp.clam_0[0UL]);
            clam_1_s = (struct clam_slice_int){clam_10_tmp, 1UL};
        }
        clam_end_5:;
    }
    return clam_0_total;
}

