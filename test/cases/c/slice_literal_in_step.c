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
    clam_1_s = (struct clam_slice_int){(&clam_2_tmp.clam_0[0UL]), 1UL};
    {
        int clam_3_i;
        clam_3_i = 0;
        struct clam_array1_int clam_7_tmp;
        while (true) {
            if ((clam_3_i < 3)) {
            } else {
                goto clam_end_4;
            }
            {
                clam_0_total = clam_add_int(clam_0_total, clam_1_s.clam_0[clam_index_signed(0, clam_1_s.clam_1, 5, 19)], 5, 15);
            }
            int clam_6_tmp = clam_3_i;
            clam_3_i = clam_add_int(clam_6_tmp, 1, 4, 29);
            clam_7_tmp = (struct clam_array1_int){{clam_3_i}};
            clam_1_s = (struct clam_slice_int){(&clam_7_tmp.clam_0[0UL]), 1UL};
        }
        clam_end_4:;
    }
    return clam_0_total;
}

