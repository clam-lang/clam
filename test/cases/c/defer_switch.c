#include "clam.h"
static const char* clam_file = "defer_switch.clm";

extern void clam_extern_done(int) CLAM_SYMBOL("done");
extern void clam_defer_switch_falls(int);

void clam_defer_switch_falls(int clam_0_n) {
    {
        {
            {
                switch (clam_0_n) {
                    case 1: goto clam_end_2;
                    case 2: goto clam_end_3;
                    default: goto clam_end_1;
                }
            }
            clam_end_2:;
            {
                {
                    clam_extern_done(1);
                }
            }
        }
        clam_end_3:;
        {
            {
                clam_extern_done(2);
            }
            goto clam_end_1;
        }
    }
    clam_end_1:;
}

