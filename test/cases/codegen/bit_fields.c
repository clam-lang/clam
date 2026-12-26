#include "clam.h"
static const char* clam_file = "bit_fields.clm";

struct clam_bit_fields_Flags;
struct clam_bit_fields_Flags { unsigned int clam_0 : 1; int clam_1 : 4; };
extern void clam_bit_fields_set(struct clam_bit_fields_Flags*, int);

void clam_bit_fields_set(struct clam_bit_fields_Flags* clam_0_f, int clam_1_level) {
    (*clam_0_f).clam_0 = ((unsigned int)clam_stored_unsigned(1U, 1ULL, 4, 15));
    (*clam_0_f).clam_1 = ((int)clam_stored_signed(clam_1_level, (-8LL), 7ULL, 5, 15));
    struct clam_bit_fields_Flags* clam_2_tmp = clam_0_f;
    int clam_3_tmp = ((int)(*clam_2_tmp).clam_1);
    (*clam_2_tmp).clam_1 = ((int)clam_stored_signed(clam_add_int(clam_3_tmp, 1, 6, 12), (-8LL), 7ULL, 6, 12));
}

