#include "clam.h"
static const char* clam_file = "optionals.clm";

struct clam_optionals_Node;
struct clam_optionals_Node { int clam_0; struct clam_optionals_Node* clam_1; };
extern int clam_optionals_asserted(struct clam_optionals_Node*);
extern struct clam_optionals_Node* clam_optionals_defaulted(struct clam_optionals_Node*, struct clam_optionals_Node*);
extern int clam_optionals_narrowed(struct clam_optionals_Node*);
extern int clam_optionals_length(struct clam_optionals_Node*);

int clam_optionals_asserted(struct clam_optionals_Node* clam_0_n) {
    struct clam_optionals_Node* clam_1_tmp = ((struct clam_optionals_Node*)clam_present((*clam_0_n).clam_1, 3, 38));
    return (*clam_1_tmp).clam_0;
}

struct clam_optionals_Node* clam_optionals_defaulted(struct clam_optionals_Node* clam_2_n, struct clam_optionals_Node* clam_3_other) {
    bool clam_4_tmp = (clam_2_n != ((void*)0));
    struct clam_optionals_Node* clam_5_tmp;
    if (clam_4_tmp) {
        clam_5_tmp = clam_2_n;
    } else {
        clam_5_tmp = clam_3_other;
    }
    return clam_5_tmp;
}

int clam_optionals_narrowed(struct clam_optionals_Node* clam_6_n) {
    bool clam_8_tmp = (clam_6_n != ((void*)0));
    bool clam_9_tmp = (!clam_8_tmp);
    if (clam_9_tmp) {
        return 0;
    }
    return (*clam_6_n).clam_0;
}

int clam_optionals_length(struct clam_optionals_Node* clam_10_n) {
    int clam_11_count;
    clam_11_count = 0;
    while (true) {
        bool clam_14_tmp = (clam_10_n != ((void*)0));
        if (clam_14_tmp) {
        } else {
            goto clam_end_12;
        }
        clam_11_count = clam_add_int(clam_11_count, 1, 11, 33);
        clam_10_n = (*clam_10_n).clam_1;
    }
    clam_end_12:;
    return clam_11_count;
}

