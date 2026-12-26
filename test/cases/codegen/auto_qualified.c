#include "clam.h"
static const char* clam_file = "auto_qualified.clm";

extern int clam_auto_qualified_read(int*);
extern int clam_auto_qualified_f();

int clam_auto_qualified_read(int* clam_0_p) {
    int clam_1_tmp = CLAM_VOLATILE((*clam_0_p));
    return clam_1_tmp;
}

int clam_auto_qualified_f() {
    int clam_2_a;
    clam_2_a = 1;
    int clam_3_b;
    CLAM_VOLATILE(clam_3_b) = clam_2_a;
    int clam_4_tmp = CLAM_VOLATILE(clam_3_b);
    int clam_5_tmp = clam_add_int(clam_4_tmp, 1, 6, 11);
    CLAM_VOLATILE(clam_3_b) = clam_5_tmp;
    int* clam_6_tmp = (&clam_3_b);
    int clam_7_tmp = clam_auto_qualified_read(clam_6_tmp);
    int clam_8_tmp = CLAM_VOLATILE(clam_3_b);
    int clam_9_tmp = clam_add_int(clam_7_tmp, clam_8_tmp, 7, 21);
    return clam_9_tmp;
}

