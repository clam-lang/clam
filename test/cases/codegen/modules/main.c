#include "clam.h"
static const char* clam_file = "main.clm";

struct clam_counter_Pair;
struct clam_counter_Pair { int clam_0; int clam_1; };
extern int clam_counter_start;
extern int clam_counter_next(int);
extern int clam_main_twice(struct clam_counter_Pair);

int clam_main_twice(struct clam_counter_Pair clam_0_p) {
    int clam_1_tmp = clam_counter_next(clam_0_p.clam_0);
    int clam_2_tmp = clam_counter_next(clam_counter_start);
    int clam_3_tmp = clam_add_int(clam_1_tmp, clam_2_tmp, 3, 60);
    return clam_3_tmp;
}

