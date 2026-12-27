#include "clam.h"
static const char* clam_file = "main.clm";

struct clam__C__struct_packet;
struct clam__C__struct_two;
struct clam__C__struct_packet { char clam_0; int clam_1; char clam_2; } __attribute__((packed));
#pragma pack(push, 2)
struct clam__C__struct_two { char clam_0; int clam_1 : 20; int clam_2 : 20; };
#pragma pack(pop)
extern int clam_main_sum(struct clam__C__struct_packet, struct clam__C__struct_two);

int clam_main_sum(struct clam__C__struct_packet clam_0_p, struct clam__C__struct_two clam_1_t) {
    int clam_2_tmp = clam_add_int(clam_0_p.clam_1, ((int)clam_1_t.clam_2), 3, 63);
    return clam_2_tmp;
}

