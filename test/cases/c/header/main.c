#include "clam.h"
static const char* clam_file = "main.clm";
#if __has_include("./own.h")
#include "./own.h"
#else
#include "own.h"
#endif

struct clam__C__i2;
struct clam__C__i2 { int clam_0; int clam_1; };
extern int clam_main_sum(struct clam__C__i2);
extern void clam_main_clear(struct clam__C__i2*);

int clam_main_sum(struct clam__C__i2 clam_0_p) {
    int clam_1_tmp = (add)(clam_0_p.clam_0, clam_0_p.clam_1);
    return clam_add_int(clam_1_tmp, 10, 3, 58);
}

void clam_main_clear(struct clam__C__i2* clam_2_p) {
    (*clam_2_p) = (struct clam__C__i2){};
}

