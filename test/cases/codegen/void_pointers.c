#include "clam.h"
static const char* clam_file = "void_pointers.clm";

extern void clam_void_pointers_nothing();
extern void clam_void_pointers_copy(void*, void*);
extern void clam_void_pointers_set(void*);
extern void clam_void_pointers_look(void*);
extern void* clam_void_pointers_same(void*);

void clam_void_pointers_nothing() {
}

void clam_void_pointers_copy(void* clam_0_to, void* clam_1_from) {
    (*((struct clam_void*)clam_0_to)) = (*((struct clam_void*)clam_1_from));
}

void clam_void_pointers_set(void* clam_2_p) {
    void* clam_3_tmp = clam_2_p;
    clam_void_pointers_nothing();
    (*((struct clam_void*)clam_3_tmp)) = (struct clam_void){};
}

void clam_void_pointers_look(void* clam_4_p) {
    struct clam_void clam_5_tmp = CLAM_VOLATILE((*((struct clam_void*)clam_4_p)));
}

void* clam_void_pointers_same(void* clam_6_p) {
    void* clam_7_tmp = (&(*((struct clam_void*)clam_6_p)));
    return clam_7_tmp;
}

