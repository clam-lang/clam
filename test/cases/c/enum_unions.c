#include "clam.h"
static const char* clam_file = "enum_unions.clm";

struct clam_enum_unions_1;
struct clam_enum_unions_Shape;
struct clam_enum_unions_1 { int clam_0; int clam_1; };
struct clam_enum_unions_Shape { int clam_tag; union { int clam_0; struct clam_enum_unions_1 clam_1; }; };
extern int clam_enum_unions_area(struct clam_enum_unions_Shape);
extern void clam_enum_unions_grow(struct clam_enum_unions_Shape*);

int clam_enum_unions_area(struct clam_enum_unions_Shape clam_0_s) {
    {
        {
            {
                {
                    {
                        switch (clam_0_s.clam_tag) {
                            case 0: goto clam_end_2;
                            case 1: goto clam_end_4;
                            case 2: goto clam_end_6;
                            default: goto clam_end_7;
                        }
                    }
                    clam_end_7:;
                    clam_fail(clam_file, 4, 12, "the `switch` has no case for the value of its enum");
                }
                clam_end_2:;
                {
                    int clam_3_r = clam_0_s.clam_0;
                    return clam_mul_int(clam_mul_int(3, clam_3_r, 5, 35), clam_3_r, 5, 39);
                }
            }
            clam_end_4:;
            {
                struct clam_enum_unions_1 clam_5_r = clam_0_s.clam_1;
                return clam_mul_int(clam_5_r.clam_0, clam_5_r.clam_1, 6, 35);
            }
        }
        clam_end_6:;
        {
            return 0;
        }
    }
    clam_end_1:;
}

void clam_enum_unions_grow(struct clam_enum_unions_Shape* clam_8_s) {
    {
        struct clam_enum_unions_Shape* clam_10_tmp = clam_8_s;
        {
            {
                switch ((*clam_10_tmp).clam_tag) {
                    case 1: goto clam_end_11;
                    default: goto clam_end_15;
                }
            }
            clam_end_11:;
            {
                struct clam_enum_unions_1* clam_12_r = (&(*clam_10_tmp).clam_1);
                struct clam_enum_unions_1* clam_13_tmp = clam_12_r;
                int clam_14_tmp = (*clam_13_tmp).clam_0;
                (*clam_13_tmp).clam_0 = clam_add_int(clam_14_tmp, 1, 12, 28);
                goto clam_end_9;
            }
        }
        clam_end_15:;
        {
            (*clam_8_s) = (struct clam_enum_unions_Shape){.clam_tag = 2};
        }
    }
    clam_end_9:;
}

