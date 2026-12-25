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
            if ((clam_1_i < clam_0_n)) {
            } else {
                goto clam_end_2;
            }
            {
                {
                    {
                        if ((clam_1_i == 1)) {
                            {
                                clam_extern_done(1);
                            }
                            goto clam_end_3;
                        }
                    }
                    {
                        if ((clam_1_i == 2)) {
                            {
                                clam_extern_done(1);
                            }
                            goto clam_end_2;
                        }
                    }
                    {
                        if ((clam_1_i == 3)) {
                            {
                                clam_extern_done(1);
                            }
                            {
                                clam_extern_done(0);
                            }
                            return;
                        }
                    }
                    clam_extern_done(2);
                    {
                        clam_extern_done(1);
                    }
                }
            }
            clam_end_3:;
            int clam_4_tmp = clam_1_i;
            clam_1_i = clam_add_int(clam_4_tmp, 1, 5, 29);
        }
        clam_end_2:;
    }
    {
        clam_extern_done(0);
    }
}

void clam_defer_loops_outer(bool clam_5_b) {
    while (true) {
        if (true) {
        } else {
            goto clam_end_6;
        }
        {
            while (true) {
                if (true) {
                } else {
                    goto clam_end_8;
                }
                {
                    {
                        if (clam_5_b) {
                            {
                                clam_extern_done(2);
                            }
                            {
                                clam_extern_done(1);
                            }
                            goto clam_end_6;
                        }
                    }
                    {
                        clam_extern_done(2);
                    }
                }
            }
            clam_end_8:;
        }
    }
    clam_end_6:;
}

