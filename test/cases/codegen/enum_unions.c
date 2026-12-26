#include "clam.h"
static const char* clam_file = "enum_unions.clm";

struct clam_enum_unions_1;
struct clam_enum_unions_Shape;
struct clam_enum_unions_1 { int clam_0; int clam_1; };
struct clam_enum_unions_Shape { int clam_tag; union { int clam_0; struct clam_enum_unions_1 clam_1; struct clam_void clam_2; }; };
extern int clam_enum_unions_area(struct clam_enum_unions_Shape);
extern void clam_enum_unions_grow(struct clam_enum_unions_Shape*);

int clam_enum_unions_area(struct clam_enum_unions_Shape clam_0_s) {
    switch (clam_0_s.clam_tag) {
        case 0: goto clam_end_2;
        case 1: goto clam_end_6;
        case 2: goto clam_end_9;
        default: goto clam_end_10;
    }
    clam_end_10:;
    clam_fail(clam_file, 4, 12, "the `switch` has no case for the value of its enum");
    clam_end_2:;
    {
        int clam_3_r = clam_0_s.clam_0;
        int clam_4_tmp = clam_mul_int(3, clam_3_r, 5, 35);
        int clam_5_tmp = clam_mul_int(clam_4_tmp, clam_3_r, 5, 39);
        return clam_5_tmp;
    }
    clam_end_6:;
    {
        struct clam_enum_unions_1 clam_7_r = clam_0_s.clam_1;
        int clam_8_tmp = clam_mul_int(clam_7_r.clam_0, clam_7_r.clam_1, 6, 35);
        return clam_8_tmp;
    }
    clam_end_9:;
    return 0;
    clam_end_1:;
}

void clam_enum_unions_grow(struct clam_enum_unions_Shape* clam_11_s) {
    struct clam_enum_unions_Shape* clam_13_tmp = clam_11_s;
    switch ((*clam_13_tmp).clam_tag) {
        case 1: goto clam_end_14;
        default: goto clam_end_16;
    }
    clam_end_14:;
    {
        struct clam_enum_unions_1* clam_15_r = (&(*clam_13_tmp).clam_1);
        (*clam_15_r).clam_0 = clam_add_int((*clam_15_r).clam_0, 1, 12, 28);
        goto clam_end_12;
    }
    clam_end_16:;
    (*clam_11_s) = (struct clam_enum_unions_Shape){.clam_tag = 2, .clam_2 = (struct clam_void){}};
    clam_end_12:;
}

