#include "clam.h"
static const char* clam_file = "switch.clm";

extern int clam_switch_plain(int);
extern int clam_switch_falls(int);

int clam_switch_plain(int clam_0_n) {
    {
        {
            {
                {
                    switch (clam_0_n) {
                        case 1: case 2: goto clam_end_2;
                        case 3: goto clam_end_3;
                        default: goto clam_end_4;
                    }
                }
                clam_end_2:;
                {
                    return 10;
                }
            }
            clam_end_3:;
            {
                clam_0_n = 4;
                goto clam_end_1;
            }
        }
        clam_end_4:;
        {
            clam_0_n = 5;
        }
    }
    clam_end_1:;
    return clam_0_n;
}

int clam_switch_falls(int clam_5_n) {
    int clam_6_total;
    clam_6_total = 0;
    {
        {
            {
                switch (clam_5_n) {
                    case 1: goto clam_end_8;
                    case 2: goto clam_end_9;
                    default: goto clam_end_7;
                }
            }
            clam_end_8:;
            {
                clam_6_total = clam_add_int(clam_6_total, 1, 13, 23);
            }
        }
        clam_end_9:;
        {
            clam_6_total = clam_add_int(clam_6_total, 2, 14, 23);
        }
    }
    clam_end_7:;
    return clam_6_total;
}

