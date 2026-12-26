#include "clam.h"
static const char* clam_file = "loops.clm";

extern void clam_loops_use(int);
extern void clam_loops_while_(int);
extern void clam_loops_do_(int);
extern void clam_loops_for_(int);
extern void clam_loops_named(int);

void clam_loops_use(int clam_0_n) {
}

void clam_loops_while_(int clam_1_n) {
    while (true) {
        bool clam_4_tmp = (clam_1_n > 0);
        if (clam_4_tmp) {
        } else {
            goto clam_end_2;
        }
        clam_1_n = clam_sub_int(clam_1_n, 1, 3, 37);
    }
    clam_end_2:;
}

void clam_loops_do_(int clam_5_n) {
    while (true) {
        clam_5_n = clam_sub_int(clam_5_n, 1, 4, 23);
        bool clam_8_tmp = (clam_5_n > 0);
        if (clam_8_tmp) {
        } else {
            goto clam_end_6;
        }
    }
    clam_end_6:;
}

void clam_loops_for_(int clam_9_n) {
    int clam_10_i;
    clam_10_i = 0;
    while (true) {
        bool clam_13_tmp = (clam_10_i < clam_9_n);
        if (clam_13_tmp) {
        } else {
            goto clam_end_11;
        }
        bool clam_15_tmp = (clam_10_i == 3);
        if (clam_15_tmp) {
            goto clam_end_12;
        }
        bool clam_17_tmp = (clam_10_i == 5);
        if (clam_17_tmp) {
            goto clam_end_11;
        }
        clam_loops_use(clam_10_i);
        clam_end_12:;
        clam_10_i = clam_add_int(clam_10_i, 1, 6, 29);
    }
    clam_end_11:;
}

void clam_loops_named(int clam_18_n) {
    while (true) {
        while (true) {
            if (true) {
            } else {
                goto clam_end_21;
            }
            bool clam_24_tmp = (clam_18_n == 1);
            if (clam_24_tmp) {
                goto clam_end_20;
            }
            goto clam_end_19;
        }
        clam_end_21:;
        clam_end_20:;
    }
    clam_end_19:;
}

