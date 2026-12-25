#include "clam.h"
static const char* clam_file = "structs.clm";

struct clam_structs_m13;
struct clam_structs_m51;
struct clam_structs_m98;
struct clam_structs_m13 { int clam_0; int clam_1; };
struct clam_structs_m51 { struct clam_structs_m13 clam_0; struct clam_structs_m13 clam_1; };
struct clam_structs_m98 { };
extern struct clam_structs_m13 clam_structs_swapped(struct clam_structs_m13);
extern struct clam_structs_m51 clam_structs_line(int);
extern void clam_structs_move(struct clam_structs_m13*, int);
extern struct clam_structs_m98 clam_structs_nothing(struct clam_structs_m98);

struct clam_structs_m13 clam_structs_swapped(struct clam_structs_m13 clam_0_p) {
    return (struct clam_structs_m13){clam_0_p.clam_1, clam_0_p.clam_0};
}

struct clam_structs_m51 clam_structs_line(int clam_1_n) {
    return (struct clam_structs_m51){(struct clam_structs_m13){}, (struct clam_structs_m13){clam_1_n, clam_1_n}};
}

void clam_structs_move(struct clam_structs_m13* clam_2_p, int clam_3_by) {
    struct clam_structs_m13* clam_4_tmp = clam_2_p;
    (*clam_4_tmp).clam_0 = clam_add_int((*clam_4_tmp).clam_0, clam_3_by, 7, 35);
}

struct clam_structs_m98 clam_structs_nothing(struct clam_structs_m98 clam_5_e) {
    return clam_5_e;
}

