#include "clam.h"
static const char* clam_file = "floats.clm";

extern double clam_floats_area(double);
extern float clam_floats_negative(float);
extern int clam_floats_truncated(double);
extern double clam_floats_widened(int);

double clam_floats_area(double clam_0_r) {
    double clam_1_tmp = ((0x1.cp+1) * clam_0_r);
    double clam_2_tmp = (clam_1_tmp * clam_0_r);
    return clam_2_tmp;
}

float clam_floats_negative(float clam_3_x) {
    float clam_4_tmp = (-clam_3_x);
    return clam_4_tmp;
}

int clam_floats_truncated(double clam_5_x) {
    int clam_6_tmp = ((int)clam_to_integer_signed(clam_5_x, (-0x1.00000002p+31), (0x1p+31), 3, 34));
    return clam_6_tmp;
}

double clam_floats_widened(int clam_7_n) {
    double clam_8_tmp = ((double)clam_7_n);
    double clam_9_tmp = (clam_8_tmp / (0x1p+1));
    return clam_9_tmp;
}

