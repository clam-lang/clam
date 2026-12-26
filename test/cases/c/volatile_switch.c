#include "clam.h"
static const char* clam_file = "volatile_switch.clm";

struct clam_volatile_switch_Shape;
struct clam_volatile_switch_Shape { int clam_tag; union { int clam_0; long clam_1; }; };
extern long clam_volatile_switch_copied(struct clam_volatile_switch_Shape*);
extern void clam_volatile_switch_pointed(struct clam_volatile_switch_Shape*);

long clam_volatile_switch_copied(struct clam_volatile_switch_Shape* clam_0_s) {
    struct clam_volatile_switch_Shape* clam_2_tmp = clam_0_s;
    struct clam_volatile_switch_Shape clam_3_tmp = (*(volatile typeof(*clam_2_tmp)*)clam_2_tmp);
    switch (clam_3_tmp.clam_tag) {
        case 0: goto clam_end_4;
        case 1: goto clam_end_6;
        case 2: goto clam_end_8;
        default: goto clam_end_9;
    }
    clam_end_9:;
    clam_fail(clam_file, 4, 12, "the `switch` has no case for the value of its enum");
    clam_end_4:;
    {
        int clam_5_n = clam_3_tmp.clam_0;
        return ((long)clam_5_n);
    }
    clam_end_6:;
    {
        long clam_7_n = clam_3_tmp.clam_1;
        return clam_7_n;
    }
    clam_end_8:;
    {
        return 0L;
    }
    clam_end_1:;
}

void clam_volatile_switch_pointed(struct clam_volatile_switch_Shape* clam_10_s) {
    struct clam_volatile_switch_Shape* clam_12_tmp = clam_10_s;
    struct clam_volatile_switch_Shape clam_13_tmp = (*(volatile typeof(*clam_12_tmp)*)clam_12_tmp);
    switch (clam_13_tmp.clam_tag) {
        case 0: goto clam_end_14;
        default: goto clam_end_16;
    }
    clam_end_14:;
    {
        int* clam_15_n = (&(*clam_12_tmp).clam_0);
        (*(volatile typeof(*clam_15_n)*)clam_15_n) = 1;
        goto clam_end_11;
    }
    clam_end_16:;
    {
    }
    clam_end_11:;
}

