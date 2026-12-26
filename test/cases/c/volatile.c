#include "clam.h"
static const char* clam_file = "volatile.clm";

extern int clam_volatile_ticks;
extern int clam_volatile_twice();
extern void clam_volatile_step(int*);
int clam_volatile_ticks = 0;

int clam_volatile_twice() {
    int clam_1_tmp = (*(volatile typeof(clam_volatile_ticks)*)&clam_volatile_ticks);
    int clam_2_tmp = clam_1_tmp;
    int clam_0_tmp = (*(volatile typeof(clam_volatile_ticks)*)&clam_volatile_ticks);
    return clam_add_int(clam_2_tmp, clam_0_tmp, 3, 28);
}

void clam_volatile_step(int* clam_3_at) {
    int* clam_4_tmp = clam_3_at;
    int clam_5_tmp = (*(volatile typeof(*clam_4_tmp)*)clam_4_tmp);
    (*(volatile typeof(*clam_4_tmp)*)clam_4_tmp) = clam_add_int(clam_5_tmp, 1, 4, 35);
}

