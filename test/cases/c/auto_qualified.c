#include "clam.h"
static const char* clam_file = "auto_qualified.clm";

extern int clam_auto_qualified_read(int*);
extern int clam_auto_qualified_f();

int clam_auto_qualified_read(int* clam_0_p) {
    int clam_1_tmp = (*(volatile typeof(*clam_0_p)*)clam_0_p);
    return clam_1_tmp;
}

int clam_auto_qualified_f() {
    int clam_2_a;
    clam_2_a = 1;
    int clam_3_b;
    (*(volatile typeof(clam_3_b)*)&clam_3_b) = clam_2_a;
    int clam_4_tmp = (*(volatile typeof(clam_3_b)*)&clam_3_b);
    (*(volatile typeof(clam_3_b)*)&clam_3_b) = clam_add_int(clam_4_tmp, 1, 6, 11);
    int clam_6_tmp = clam_auto_qualified_read((&clam_3_b));
    int clam_7_tmp = clam_6_tmp;
    int clam_5_tmp = (*(volatile typeof(clam_3_b)*)&clam_3_b);
    return clam_add_int(clam_7_tmp, clam_5_tmp, 7, 21);
}

