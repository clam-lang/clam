#include "clam.h"
static const char* clam_file = "defer_return.clm";

extern void clam_extern_done(int) CLAM_SYMBOL("done");
extern int clam_defer_return_value_first();
extern int clam_defer_return_exits(int);

int clam_defer_return_value_first() {
    int clam_0_n;
    clam_0_n = 1;
    int clam_1_tmp = clam_0_n;
    {
        clam_0_n = 5;
    }
    return clam_1_tmp;
}

int clam_defer_return_exits(int clam_2_n) {
    {
        if ((clam_2_n == 1)) {
            {
                clam_extern_done(1);
            }
            return 10;
        }
    }
    {
        if ((clam_2_n == 2)) {
            {
                clam_extern_done(2);
            }
            {
                clam_extern_done(1);
            }
            return 20;
        }
    }
    int clam_3_tmp = clam_2_n;
    {
        clam_extern_done(2);
    }
    {
        clam_extern_done(1);
    }
    return clam_3_tmp;
}

