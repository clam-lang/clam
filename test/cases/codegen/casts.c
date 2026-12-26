#include "clam.h"
static const char* clam_file = "casts.clm";

extern unsigned char clam_casts_wrapped(int);
extern bool clam_casts_truth(int);
extern unsigned long clam_casts_address(int*);
extern int* clam_casts_found(unsigned long);

unsigned char clam_casts_wrapped(int clam_0_n) {
    unsigned char clam_1_tmp = ((unsigned char)clam_0_n);
    return clam_1_tmp;
}

bool clam_casts_truth(int clam_2_n) {
    bool clam_3_tmp = (clam_2_n != 0);
    return clam_3_tmp;
}

unsigned long clam_casts_address(int* clam_4_p) {
    unsigned long clam_5_tmp = ((unsigned long)clam_4_p);
    return clam_5_tmp;
}

int* clam_casts_found(unsigned long clam_6_address) {
    int* clam_7_tmp = ((int*)clam_6_address);
    int* clam_8_tmp = ((int*)clam_present(clam_7_tmp, 4, 56));
    return clam_8_tmp;
}

