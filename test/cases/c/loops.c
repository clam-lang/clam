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
        if ((clam_1_n > 0)) {
        } else {
            goto clam_end_2;
        }
        int clam_4_tmp = clam_1_n;
        clam_1_n = clam_sub_int(clam_4_tmp, 1, 3, 37);
    }
    clam_end_2:;
}

void clam_loops_do_(int clam_5_n) {
    while (true) {
        int clam_8_tmp = clam_5_n;
        clam_5_n = clam_sub_int(clam_8_tmp, 1, 4, 23);
        if ((clam_5_n > 0)) {
        } else {
            goto clam_end_6;
        }
    }
    clam_end_6:;
}

void clam_loops_for_(int clam_9_n) {
    {
        int clam_10_i;
        clam_10_i = 0;
        while (true) {
            if ((clam_10_i < clam_9_n)) {
            } else {
                goto clam_end_11;
            }
            {
                {
                    {
                        if ((clam_10_i == 3)) {
                            goto clam_end_12;
                        }
                    }
                    {
                        if ((clam_10_i == 5)) {
                            goto clam_end_11;
                        }
                    }
                    clam_loops_use(clam_10_i);
                }
            }
            clam_end_12:;
            int clam_13_tmp = clam_10_i;
            clam_10_i = clam_add_int(clam_13_tmp, 1, 6, 29);
        }
        clam_end_11:;
    }
}

void clam_loops_named(int clam_14_n) {
    {
        while (true) {
            {
                {
                    while (true) {
                        if (true) {
                        } else {
                            goto clam_end_17;
                        }
                        {
                            {
                                if ((clam_14_n == 1)) {
                                    goto clam_end_16;
                                }
                            }
                            goto clam_end_15;
                        }
                    }
                    clam_end_17:;
                }
            }
            clam_end_16:;
        }
        clam_end_15:;
    }
}

