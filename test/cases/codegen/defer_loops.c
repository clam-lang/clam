#include "clam.h"
static const char* clam_file = "defer_loops.clm";

extern void clam_extern_done(int) CLAM_SYMBOL("done");
extern void clam_defer_loops_each(int);
extern void clam_defer_loops_outer(bool);

void clam_defer_loops_each(int clam_0_n) {
    {
        int clam_1_i;
        clam_1_i = 0;
        while (true) {
            bool clam_4_tmp = (clam_1_i < clam_0_n);
            if (clam_4_tmp) {
            } else {
                goto clam_end_2;
            }
            bool clam_6_tmp = (clam_1_i == 1);
            if (clam_6_tmp) {
                clam_extern_done(1);
                goto clam_end_3;
            }
            bool clam_8_tmp = (clam_1_i == 2);
            if (clam_8_tmp) {
                clam_extern_done(1);
                goto clam_end_2;
            }
            bool clam_10_tmp = (clam_1_i == 3);
            if (clam_10_tmp) {
                clam_extern_done(1);
                clam_extern_done(0);
                return;
            }
            clam_extern_done(2);
            clam_extern_done(1);
            clam_end_3:;
            clam_1_i = clam_add_int(clam_1_i, 1, 5, 29);
        }
        clam_end_2:;
    }
    clam_extern_done(0);
}

void clam_defer_loops_outer(bool clam_11_b) {
    while (true) {
        if (true) {
        } else {
            goto clam_end_12;
        }
        while (true) {
            if (true) {
            } else {
                goto clam_end_14;
            }
            if (clam_11_b) {
                clam_extern_done(2);
                clam_extern_done(1);
                goto clam_end_12;
            }
            clam_extern_done(2);
        }
        clam_end_14:;
    }
    clam_end_12:;
}

