#include "clam.h"
static const char* clam_file = "arithmetic.clm";

extern int clam_arithmetic_signed_(int, int);
extern unsigned int clam_arithmetic_unsigned_(unsigned int, unsigned int);
extern long clam_arithmetic_widened(int, long);
extern int clam_arithmetic_bits(int, unsigned char);
extern void clam_arithmetic_compound(int);

int clam_arithmetic_signed_(int clam_0_a, int clam_1_b) {
    return clam_add_int(clam_0_a, clam_mul_int(clam_1_b, clam_sub_int(0, clam_0_a, 1, 44), 1, 42), 1, 38);
}

unsigned int clam_arithmetic_unsigned_(unsigned int clam_2_a, unsigned int clam_3_b) {
    return clam_sub_uint(clam_2_a, clam_3_b, 2, 67);
}

long clam_arithmetic_widened(int clam_4_a, long clam_5_b) {
    return clam_rem_long(clam_div_long(((long)clam_4_a), clam_5_b, 3, 40), 3L, 3, 44);
}

int clam_arithmetic_bits(int clam_6_a, unsigned char clam_7_count) {
    return clam_shl_int(((clam_6_a & 7) | (8 ^ ((int)(~clam_6_a)))), ((int)clam_7_count), 4, 64);
}

void clam_arithmetic_compound(int clam_8_n) {
    clam_8_n = clam_add_int(clam_8_n, 2, 7, 7);
    int clam_9_tmp = clam_8_n;
    clam_8_n = clam_add_int(clam_9_tmp, 1, 8, 6);
    int clam_10_before;
    int clam_11_tmp = clam_8_n;
    clam_8_n = clam_sub_int(clam_11_tmp, 1, 9, 19);
    clam_10_before = clam_11_tmp;
}

