#include "clam.h"
static const char* clam_file = "main.clm";

extern void clam_main_add(void*);
extern void clam_stack_push(void*, int);

void clam_main_add(void* clam_0_s) {
    clam_stack_push(clam_0_s, 1);
}

