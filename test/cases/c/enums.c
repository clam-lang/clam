#include "clam.h"
static const char* clam_file = "enums.clm";

extern int clam_enums_flipped(int);
extern int clam_enums_number(unsigned char);
extern int clam_enums_checked(int);

int clam_enums_flipped(int clam_0_c) {
    {
        {
            {
                {
                    switch (clam_0_c) {
                        case 0: goto clam_end_2;
                        case 5: goto clam_end_3;
                        default: goto clam_end_4;
                    }
                }
                clam_end_4:;
                clam_fail(clam_file, 5, 12, "the `switch` has no case for the value of its enum");
            }
            clam_end_2:;
            {
                return 5;
            }
        }
        clam_end_3:;
        {
            return 0;
        }
    }
    clam_end_1:;
}

int clam_enums_number(unsigned char clam_5_s) {
    return ((int)clam_5_s);
}

int clam_enums_checked(int clam_6_n) {
    int clam_7_tmp = clam_6_n;
    {
        {
            switch (clam_7_tmp) {
                case 0: case 5: goto clam_end_8;
                default: goto clam_end_9;
            }
        }
        clam_end_9:;
        clam_fail(clam_file, 11, 31, "no enumerator has the value of the operand of `#to_enum`");
    }
    clam_end_8:;
    return ((int)clam_7_tmp);
}

