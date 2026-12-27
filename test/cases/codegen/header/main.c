#include "clam.h"
static const char* clam_file = "main.clm";
# 1 "clam-headers" 1 3
#if __has_include("own.h")
#include "own.h"
#else
#include "own.h"
#endif
# 10 "" 2

struct clam__C__struct_point;
struct clam__C__struct_point { int clam_0; int clam_1; };
extern int clam_main_sum(struct clam__C__struct_point);
extern void clam_main_clear(struct clam__C__struct_point*);

int clam_main_sum(struct clam__C__struct_point clam_0_p) {
    int clam_1_tmp = (add)(clam_0_p.clam_0, clam_0_p.clam_1);
    int clam_2_tmp = clam_add_int(clam_1_tmp, 10, 3, 58);
    return clam_2_tmp;
}

void clam_main_clear(struct clam__C__struct_point* clam_3_p) {
    (*clam_3_p) = (struct clam__C__struct_point){};
}

