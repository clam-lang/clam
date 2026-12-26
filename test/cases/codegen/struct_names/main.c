#include "clam.h"
static const char* clam_file = "main.clm";

struct clam_main_Pair;
struct clam_shape_1;
struct clam_shape_Pair;
struct clam_main_2_Pair;
struct clam_array2_int;
struct clam_main_3_Pair;
struct clam_shape_2;
struct clam_shape_Other;
struct clam_array2_struct_main_3_Pair;
struct clam_main_Pair { bool clam_0; };
struct clam_shape_1 { int clam_0; };
struct clam_shape_Pair { int clam_0; struct clam_shape_1 clam_1; };
struct clam_main_2_Pair { struct clam_shape_Pair clam_0; };
struct clam_array2_int { int clam_0[2]; };
struct clam_main_3_Pair { struct clam_array2_int clam_0; };
struct clam_shape_2 { bool clam_0; };
struct clam_shape_Other { struct clam_shape_2 clam_0; };
struct clam_array2_struct_main_3_Pair { struct clam_main_3_Pair clam_0[2]; };
extern int clam_main_f();
extern struct clam_shape_Pair clam_shape_pair();

int clam_main_f() {
    struct clam_main_Pair clam_0_pair;
    clam_0_pair = (struct clam_main_Pair){true};
    struct clam_main_2_Pair clam_1_other;
    struct clam_shape_Pair clam_2_tmp = clam_shape_pair();
    clam_1_other = (struct clam_main_2_Pair){clam_2_tmp};
    {
        struct clam_array2_struct_main_3_Pair clam_3_pairs;
        clam_3_pairs = (struct clam_array2_struct_main_3_Pair){};
        if (clam_0_pair.clam_0) {
            unsigned long clam_5_tmp = clam_index_signed(1, 2UL, 12, 35);
            unsigned long clam_6_tmp = clam_index_signed(0, 2UL, 12, 44);
            return clam_3_pairs.clam_0[clam_5_tmp].clam_0.clam_0[clam_6_tmp];
        }
    }
    return clam_1_other.clam_0.clam_1.clam_0;
}

