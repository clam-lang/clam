#include "clam.h"
static const char* clam_file = "externs.clm";

extern int clam_extern_putchar(int) CLAM_SYMBOL("putchar");
extern int clam_extern_errno_like CLAM_SYMBOL("errno_like");
extern void clam_externs_newline();
extern int clam_externs_last();

void clam_externs_newline() {
    int clam_0_tmp = clam_extern_putchar(10);
}

int clam_externs_last() {
    return clam_extern_errno_like;
}

