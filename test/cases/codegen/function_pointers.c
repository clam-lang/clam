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

struct clam_array2_function2_int_int_int clam_function_pointers_pair(clam_function clam_9_op) {
    return (struct clam_array2_function2_int_int_int){{clam_9_op, ((clam_function)clam_function_pointers_add)}};
}

void clam_function_pointers_nothing() {
}

struct clam_array2_function0_void clam_function_pointers_others() {
    return (struct clam_array2_function0_void){{((clam_function)clam_function_pointers_nothing), ((clam_function)clam_function_pointers_nothing)}};
}

