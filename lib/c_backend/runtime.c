#include "clam.h"
#include <stdio.h>
#include <stdlib.h>

[[noreturn]] void clam_fail(const char* file, int line, int column, const char* reason) {
    fprintf(stderr, "%s:%d:%d: check failed: %s\n", file, line, column, reason);
    abort();
}
