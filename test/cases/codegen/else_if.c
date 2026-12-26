#include "clam.h"
static const char* clam_file = "else_if.clm";

extern void clam_else_if_use(int);
extern void clam_else_if_chain(int);
extern void clam_else_if_two(bool);

void clam_else_if_use(int clam_0_n) {
}

void clam_else_if_chain(int clam_1_n) {
    bool clam_3_tmp = (clam_1_n == 1);
    if (clam_3_tmp) {
        clam_else_if_use(1);
        goto clam_end_2;
    }
    int clam_4_m;
    clam_4_m = clam_add_int(clam_1_n, 1, 5, 24);
    bool clam_5_tmp = (clam_4_m == 3);
    if (clam_5_tmp) {
        clam_else_if_use(clam_4_m);
        goto clam_end_2;
    }
    bool clam_6_tmp = (clam_1_n == 3);
    if (clam_6_tmp) {
        return;
    } else {
        clam_else_if_use(4);
    }
    clam_end_2:;
}

void clam_else_if_two(bool clam_7_up) {
    if (clam_7_up) {
        clam_else_if_use(1);
    } else {
        clam_else_if_use(2);
    }
}

