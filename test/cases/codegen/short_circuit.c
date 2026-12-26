#include "clam.h"
static const char* clam_file = "short_circuit.clm";

extern bool clam_short_circuit_check(int);
extern bool clam_short_circuit_plain(bool, bool);
extern bool clam_short_circuit_effects(int);
extern int clam_short_circuit_chosen(bool, int);

bool clam_short_circuit_check(int clam_0_n) {
    bool clam_1_tmp = (clam_0_n > 0);
    return clam_1_tmp;
}

bool clam_short_circuit_plain(bool clam_2_a, bool clam_3_b) {
    bool clam_4_tmp;
    if (clam_2_a) {
        clam_4_tmp = clam_3_b;
    } else {
        clam_4_tmp = false;
    }
    bool clam_5_tmp;
    if (clam_4_tmp) {
        clam_5_tmp = true;
    } else {
        clam_5_tmp = (!clam_2_a);
    }
    return clam_5_tmp;
}

bool clam_short_circuit_effects(int clam_6_n) {
    bool clam_7_tmp = clam_short_circuit_check(clam_6_n);
    bool clam_10_tmp;
    if (clam_7_tmp) {
        int clam_8_tmp = clam_sub_int(clam_6_n, 1, 4, 50);
        bool clam_9_tmp = clam_short_circuit_check(clam_8_tmp);
        clam_10_tmp = clam_9_tmp;
    } else {
        clam_10_tmp = false;
    }
    return clam_10_tmp;
}

int clam_short_circuit_chosen(bool clam_11_up, int clam_12_n) {
    int clam_13_tmp;
    if (clam_11_up) {
        clam_13_tmp = clam_add_int(clam_12_n, 1, 5, 44);
    } else {
        clam_13_tmp = clam_sub_int(clam_12_n, 1, 5, 52);
    }
    return clam_13_tmp;
}

