#include "clam.h"
static const char* clam_file = "casts.clm";

extern unsigned char clam_casts_wrapped(int);
extern bool clam_casts_truth(int);
extern unsigned long clam_casts_address(int*);
extern int* clam_casts_found(unsigned long);

unsigned char clam_casts_wrapped(int clam_0_n) {
    return ((unsigned char)clam_0_n);
}

bool clam_casts_truth(int clam_1_n) {
    return (clam_1_n != 0);
}

unsigned long clam_casts_address(int* clam_2_p) {
    return ((unsigned long)clam_2_p);
}

int* clam_casts_found(unsigned long clam_3_address) {
    return ((int*)clam_present(((int*)clam_3_address), 4, 56));
}

