#include "clam.h"
static const char* clam_file = "case_lifetime.clm";

extern int clam_case_lifetime_f(int);

int clam_case_lifetime_f(int clam_0_n) {
    int* clam_1_p;
    clam_1_p = (&clam_0_n);
    {
        int clam_4_five;
        {
            {
                switch (clam_0_n) {
                    case 1: goto clam_end_3;
                    case 2: goto clam_end_5;
                    default: goto clam_end_2;
                }
            }
            clam_end_3:;
            {
                clam_4_five = 5;
                clam_1_p = (&clam_4_five);
            }
        }
        clam_end_5:;
        {
            {
                int clam_6_seven;
                clam_6_seven = 7;
                return clam_add_int((*clam_1_p), clam_6_seven, 10, 23);
            }
        }
    }
    clam_end_2:;
    return 0;
}

