#include "clam.h"
static const char* clam_file = "arithmetic.clm";

extern int clam_arithmetic_signed_(int, int);
extern unsigned int clam_arithmetic_unsigned_(unsigned int, unsigned int);
extern long clam_arithmetic_widened(int, long);
extern int clam_arithmetic_bits(int, unsigned char);
extern void clam_arithmetic_compound(int);

int clam_arithmetic_signed_(int clam_0_a, int clam_1_b) {
    int clam_2_tmp = clam_sub_int(0, clam_0_a, 1, 44);
    int clam_3_tmp = clam_mul_int(clam_1_b, clam_2_tmp, 1, 42);
    int clam_4_tmp = clam_add_int(clam_0_a, clam_3_tmp, 1, 38);
    return clam_4_tmp;
}

unsigned int clam_arithmetic_unsigned_(unsigned int clam_5_a, unsigned int clam_6_b) {
    unsigned int clam_7_tmp = clam_sub_uint(clam_5_a, clam_6_b, 2, 67);
    return clam_7_tmp;
}

long clam_arithmetic_widened(int clam_8_a, long clam_9_b) {
    long clam_10_tmp = ((long)clam_8_a);
    long clam_11_tmp = clam_div_long(clam_10_tmp, clam_9_b, 3, 40);
    long clam_12_tmp = clam_rem_long(clam_11_tmp, 3L, 3, 44);
    return clam_12_tmp;
}

int clam_arithmetic_bits(int clam_13_a, unsigned char clam_14_count) {
    int clam_15_tmp = (clam_13_a & 7);
    int clam_16_tmp = ((int)(~clam_13_a));
    int clam_17_tmp = (8 ^ clam_16_tmp);
    int clam_18_tmp = (clam_15_tmp | clam_17_tmp);
    int clam_19_tmp = ((int)clam_14_count);
    int clam_20_tmp = clam_shl_int(clam_18_tmp, ((unsigned long long)clam_19_tmp), 4, 64);
    return clam_20_tmp;
}

void clam_arithmetic_compound(int clam_21_n) {
    clam_21_n = clam_add_int(clam_21_n, 2, 7, 7);
    clam_21_n = clam_add_int(clam_21_n, 1, 8, 6);
    int clam_22_before;
    int clam_23_tmp = clam_21_n;
    clam_21_n = clam_sub_int(clam_23_tmp, 1, 9, 19);
    clam_22_before = clam_23_tmp;
}

