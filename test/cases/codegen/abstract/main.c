#include "clam.h"
static const char* clam_file = "main.clm";

struct clam_stack_Stack;
struct clam_array2_to_abstract_stack_Stack;
struct clam_array2_to_void;
struct clam_array2_to_abstract_stack_Stack { struct clam_stack_Stack* clam_0[2]; };
struct clam_array2_to_void { void* clam_0[2]; };
extern void clam_main_add(struct clam_stack_Stack*);
extern clam_function clam_main_copier();
extern void* clam_main_untyped(struct clam_stack_Stack*);
extern struct clam_array2_to_abstract_stack_Stack clam_main_both(struct clam_stack_Stack*);
extern struct clam_array2_to_void clam_main_any(void*);
extern void clam_stack_push(struct clam_stack_Stack*, int);
extern struct clam_stack_Stack clam_stack_copy(struct clam_stack_Stack*);

void clam_main_add(struct clam_stack_Stack* clam_0_s) {
    clam_stack_push(clam_0_s, 1);
}

clam_function clam_main_copier() {
    return ((clam_function)clam_stack_copy);
}

void* clam_main_untyped(struct clam_stack_Stack* clam_1_s) {
    void* clam_2_tmp = ((void*)clam_1_s);
    return clam_2_tmp;
}

struct clam_array2_to_abstract_stack_Stack clam_main_both(struct clam_stack_Stack* clam_3_s) {
    struct clam_array2_to_abstract_stack_Stack clam_4_tmp = (struct clam_array2_to_abstract_stack_Stack){{clam_3_s, clam_3_s}};
    return clam_4_tmp;
}

struct clam_array2_to_void clam_main_any(void* clam_5_p) {
    struct clam_array2_to_void clam_6_tmp = (struct clam_array2_to_void){{clam_5_p, clam_5_p}};
    return clam_6_tmp;
}

