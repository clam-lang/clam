#include "clam.h"
static const char* clam_file = "restrict.clm";

struct clam_array2_to_int;
struct clam_array2_to_int { int* clam_0[2]; };
extern void clam_restrict_add(unsigned long, int*, int*);
extern int clam_restrict_first(int**, struct clam_array2_to_int);

void clam_restrict_add(unsigned long clam_0_n, int* restrict clam_1_into, int* restrict clam_2_from) {
    bool clam_4_tmp = (clam_2_from == ((void*)0));
    if (clam_4_tmp) {
        return;
    }
    unsigned long clam_5_i;
    clam_5_i = 0UL;
    while (true) {
        bool clam_8_tmp = (clam_5_i < clam_0_n);
        if (clam_8_tmp) {
        } else {
            goto clam_end_6;
        }
        clam_1_into[clam_5_i] = clam_add_int(clam_1_into[clam_5_i], clam_2_from[clam_5_i], 3, 44);
        clam_5_i = clam_add_ulong(clam_5_i, 1UL, 3, 32);
    }
    clam_end_6:;
}

int clam_restrict_first(int** clam_9_at, struct clam_array2_to_int clam_10_both) {
    int* clam_11_p;
    clam_11_p = (*clam_9_at);
    unsigned long clam_12_tmp = clam_index_signed(0, 2UL, 7, 22);
    int clam_13_tmp = clam_add_int((*clam_11_p), (*clam_10_both.clam_0[clam_12_tmp]), 7, 15);
    return clam_13_tmp;
}

