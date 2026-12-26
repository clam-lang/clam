#include "clam.h"
static const char* clam_file = "function_pointers.clm";

extern int clam_function_pointers_add(int, int);
extern int clam_function_pointers_apply(clam_function, int);
extern int clam_function_pointers_called();
extern int clam_function_pointers_perhaps(clam_function);

int clam_function_pointers_add(int clam_0_a, int clam_1_b) {
    return clam_add_int(clam_0_a, clam_1_b, 3, 34);
}

int clam_function_pointers_apply(clam_function clam_2_op, int clam_3_n) {
    int clam_4_tmp = ((int (*)(int, int))clam_2_op)(clam_3_n, 1);
    return clam_4_tmp;
}

int clam_function_pointers_called() {
    int clam_5_tmp = clam_function_pointers_apply(((clam_function)clam_function_pointers_add), 2);
    return clam_5_tmp;
}

int clam_function_pointers_perhaps(clam_function clam_6_op) {
    int clam_8_tmp;
    if ((clam_6_op != ((void*)0))) {
        int clam_7_tmp = ((int (*)(int, int))clam_6_op)(1, 2);
        clam_8_tmp = clam_7_tmp;
    } else {
        clam_8_tmp = 0;
    }
    return clam_8_tmp;
}

