#include "clam.h"
static const char* clam_file = "unions.clm";

union clam_unions_Number;
union clam_unions_Number { int clam_0; float clam_1; };
extern int clam_unions_as_int(float);

int clam_unions_as_int(float clam_0_f) {
    union clam_unions_Number clam_1_n;
    clam_1_n = (union clam_unions_Number){.clam_1 = clam_0_f};
    return clam_1_n.clam_0;
}

