#include "clam.h"
static const char* clam_file = "volatile_switch.clm";

struct clam_volatile_switch_Shape;
struct clam_volatile_switch_Shape { int clam_tag; union { int clam_0; long clam_1; struct clam_void clam_2; }; };
extern long clam_volatile_switch_copied(struct clam_volatile_switch_Shape*);
extern void clam_volatile_switch_pointed(struct clam_volatile_switch_Shape*);

long clam_volatile_switch_copied(struct clam_volatile_switch_Shape* clam_0_s) {
    struct clam_volatile_switch_Shape* clam_2_tmp = clam_0_s;
    struct clam_volatile_switch_Shape clam_3_tmp = CLAM_VOLATILE((*clam_2_tmp));
    switch (clam_3_tmp.clam_tag) {
        case 0: goto clam_end_4;
        case 1: goto clam_end_7;
        case 2: goto clam_end_9;
        default: goto clam_end_10;
    }
    clam_end_10:;
    clam_fail(clam_file, 4, 12, "the `switch` has no case for the value of its enum");
    clam_end_4:;
    {
        int clam_5_n = clam_3_tmp.clam_0;
        long clam_6_tmp = ((long)clam_5_n);
        return clam_6_tmp;
    }
    clam_end_7:;
    {
        long clam_8_n = clam_3_tmp.clam_1;
        return clam_8_n;
    }
    clam_end_9:;
    return 0L;
    clam_end_1:;
}

void clam_volatile_switch_pointed(struct clam_volatile_switch_Shape* clam_11_s) {
    struct clam_volatile_switch_Shape* clam_13_tmp = clam_11_s;
    struct clam_volatile_switch_Shape clam_14_tmp = CLAM_VOLATILE((*clam_13_tmp));
    switch (clam_14_tmp.clam_tag) {
        case 0: goto clam_end_15;
        default: goto clam_end_17;
    }
    clam_end_15:;
    {
        int* clam_16_n = (&(*clam_13_tmp).clam_0);
        CLAM_VOLATILE((*clam_16_n)) = 1;
        goto clam_end_12;
    }
    clam_end_17:;
    clam_end_12:;
}

