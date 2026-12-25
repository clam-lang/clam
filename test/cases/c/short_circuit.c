#include "clam.h"
static const char* clam_file = "short_circuit.clm";

extern bool clam_short_circuit_check(int);
extern bool clam_short_circuit_plain(bool, bool);
extern bool clam_short_circuit_effects(int);
extern int clam_short_circuit_chosen(bool, int);

bool clam_short_circuit_check(int clam_0_n) {
    return (clam_0_n > 0);
}

bool clam_short_circuit_plain(bool clam_1_a, bool clam_2_b) {
    return ((clam_1_a ? clam_2_b : false) ? true : (!clam_1_a));
}

bool clam_short_circuit_effects(int clam_3_n) {
    bool clam_5_tmp = clam_short_circuit_check(clam_3_n);
    bool clam_6_tmp;
    if (clam_5_tmp) {
        bool clam_4_tmp = clam_short_circuit_check(clam_sub_int(clam_3_n, 1, 4, 50));
        clam_6_tmp = clam_4_tmp;
    } else {
        clam_6_tmp = false;
    }
    return clam_6_tmp;
}

int clam_short_circuit_chosen(bool clam_7_up, int clam_8_n) {
    return (clam_7_up ? clam_add_int(clam_8_n, 1, 5, 44) : clam_sub_int(clam_8_n, 1, 5, 52));
}

