#include "clam.h"
static const char* clam_file = "structs.clm";

struct clam_structs_Point;
struct clam_structs_Line;
struct clam_structs_Empty;
struct clam_structs_Point { int clam_0; int clam_1; };
struct clam_structs_Line { struct clam_structs_Point clam_0; struct clam_structs_Point clam_1; };
struct clam_structs_Empty { };
extern struct clam_structs_Point clam_structs_swapped(struct clam_structs_Point);
extern struct clam_structs_Line clam_structs_line(int);
extern void clam_structs_move(struct clam_structs_Point*, int);
extern struct clam_structs_Empty clam_structs_nothing(struct clam_structs_Empty);

struct clam_structs_Point clam_structs_swapped(struct clam_structs_Point clam_0_p) {
    struct clam_structs_Point clam_1_tmp = (struct clam_structs_Point){clam_0_p.clam_1, clam_0_p.clam_0};
    return clam_1_tmp;
}

struct clam_structs_Line clam_structs_line(int clam_2_n) {
    struct clam_structs_Point clam_3_tmp = (struct clam_structs_Point){clam_2_n, clam_2_n};
    struct clam_structs_Line clam_4_tmp = (struct clam_structs_Line){(struct clam_structs_Point){}, clam_3_tmp};
    return clam_4_tmp;
}

void clam_structs_move(struct clam_structs_Point* clam_5_p, int clam_6_by) {
    (*clam_5_p).clam_0 = clam_add_int((*clam_5_p).clam_0, clam_6_by, 7, 35);
}

struct clam_structs_Empty clam_structs_nothing(struct clam_structs_Empty clam_7_e) {
    return clam_7_e;
}

