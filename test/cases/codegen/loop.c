#include "clam.h"
static const char* clam_file = "loop.clm";

extern int clam_loop_first_over(int);

int clam_loop_first_over(int clam_0_limit) {
    int clam_1_n;
    clam_1_n = 1;
    while (true) {
        if ((clam_1_n == 7)) {
            int clam_4_tmp = clam_1_n;
            clam_1_n = clam_add_int(clam_4_tmp, 1, 4, 24);
            goto clam_end_3;
        }
        if ((clam_1_n > clam_0_limit)) {
            goto clam_end_2;
        }
        clam_1_n = clam_mul_int(clam_1_n, 2, 6, 11);
        clam_end_3:;
    }
    clam_end_2:;
    return clam_1_n;
}

