#include "clam.h"
static const char* clam_file = "volatile.clm";

extern int clam_volatile_ticks;
extern int clam_volatile_twice();
extern void clam_volatile_step(int*);
int clam_volatile_ticks = 0;

int clam_volatile_twice() {
    int clam_0_tmp = CLAM_VOLATILE(clam_volatile_ticks);
    int clam_1_tmp = CLAM_VOLATILE(clam_volatile_ticks);
    int clam_2_tmp = clam_add_int(clam_0_tmp, clam_1_tmp, 3, 28);
    return clam_2_tmp;
}

void clam_volatile_step(int* clam_3_at) {
    int clam_4_tmp = CLAM_VOLATILE((*clam_3_at));
    int clam_5_tmp = clam_add_int(clam_4_tmp, 1, 4, 35);
    CLAM_VOLATILE((*clam_3_at)) = clam_5_tmp;
}

