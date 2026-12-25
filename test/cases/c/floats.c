#include "clam.h"
static const char* clam_file = "floats.clm";

extern double clam_floats_area(double);
extern float clam_floats_negative(float);
extern int clam_floats_truncated(double);
extern double clam_floats_widened(int);

double clam_floats_area(double clam_0_r) {
    return (((0x1.cp+1) * clam_0_r) * clam_0_r);
}

float clam_floats_negative(float clam_1_x) {
    return (-clam_1_x);
}

int clam_floats_truncated(double clam_2_x) {
    return ((int)clam_to_integer_signed(clam_2_x, (-0x1.00000002p+31), (0x1p+31), 3, 34));
}

double clam_floats_widened(int clam_3_n) {
    return (((double)clam_3_n) / (0x1p+1));
}

