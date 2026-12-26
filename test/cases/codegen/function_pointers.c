#include "clam.h"
static const char* clam_file = "function_pointers.clm";

struct clam_array2_function2_int_int_int;
struct clam_array2_function0_void;
struct clam_array2_function2_int_int_int { clam_function clam_0[2]; };
struct clam_array2_function0_void { clam_function clam_0[2]; };
extern int clam_function_pointers_add(int, int);
extern int clam_function_pointers_apply(clam_function, int);
extern int clam_function_pointers_called();
extern int clam_function_pointers_perhaps(clam_function);
extern struct clam_array2_function2_int_int_int clam_function_pointers_pair(clam_function);
extern void clam_function_pointers_nothing();
extern struct clam_array2_function0_void clam_function_pointers_others();

int clam_function_pointers_add(int clam_0_a, int clam_1_b) {
    int clam_2_tmp = clam_add_int(clam_0_a, clam_1_b, 3, 34);
    return clam_2_tmp;
}

int clam_function_pointers_apply(clam_function clam_3_op, int clam_4_n) {
    int clam_5_tmp = ((int (*)(int, int))clam_3_op)(clam_4_n, 1);
    return clam_5_tmp;
}

int clam_function_pointers_called() {
    int clam_6_tmp = clam_function_pointers_apply(((clam_function)clam_function_pointers_add), 2);
    return clam_6_tmp;
}

int clam_function_pointers_perhaps(clam_function clam_7_op) {
    bool clam_9_tmp = (clam_7_op != ((void*)0));
    int clam_10_tmp;
    if (clam_9_tmp) {
        int clam_8_tmp = ((int (*)(int, int))clam_7_op)(1, 2);
        clam_10_tmp = clam_8_tmp;
    } else {
        clam_10_tmp = 0;
    }
    return clam_10_tmp;
}

struct clam_array2_function2_int_int_int clam_function_pointers_pair(clam_function clam_11_op) {
    struct clam_array2_function2_int_int_int clam_12_tmp = (struct clam_array2_function2_int_int_int){{clam_11_op, ((clam_function)clam_function_pointers_add)}};
    return clam_12_tmp;
}

void clam_function_pointers_nothing() {
}

struct clam_array2_function0_void clam_function_pointers_others() {
    struct clam_array2_function0_void clam_13_tmp = (struct clam_array2_function0_void){{((clam_function)clam_function_pointers_nothing), ((clam_function)clam_function_pointers_nothing)}};
    return clam_13_tmp;
}

