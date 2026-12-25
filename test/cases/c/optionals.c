#include "clam.h"
static const char* clam_file = "optionals.clm";

struct clam_optionals_Node;
struct clam_optionals_Node { int clam_0; struct clam_optionals_Node* clam_1; };
extern int clam_optionals_asserted(struct clam_optionals_Node*);
extern struct clam_optionals_Node* clam_optionals_defaulted(struct clam_optionals_Node*, struct clam_optionals_Node*);
extern int clam_optionals_narrowed(struct clam_optionals_Node*);
extern int clam_optionals_length(struct clam_optionals_Node*);

int clam_optionals_asserted(struct clam_optionals_Node* clam_0_n) {
    return (*((struct clam_optionals_Node*)clam_present((*clam_0_n).clam_1, 3, 38))).clam_0;
}

struct clam_optionals_Node* clam_optionals_defaulted(struct clam_optionals_Node* clam_1_n, struct clam_optionals_Node* clam_2_other) {
    struct clam_optionals_Node* clam_3_tmp = clam_1_n;
    return ((clam_3_tmp != 0) ? clam_3_tmp : clam_2_other);
}

int clam_optionals_narrowed(struct clam_optionals_Node* clam_4_n) {
    {
        if ((!(clam_4_n != 0))) {
            return 0;
        }
    }
    return (*clam_4_n).clam_0;
}

int clam_optionals_length(struct clam_optionals_Node* clam_5_n) {
    int clam_6_count;
    clam_6_count = 0;
    while (true) {
        if ((clam_5_n != ((void*)0))) {
        } else {
            goto clam_end_7;
        }
        {
            int clam_9_tmp = clam_6_count;
            clam_6_count = clam_add_int(clam_9_tmp, 1, 11, 33);
            clam_5_n = (*clam_5_n).clam_1;
        }
    }
    clam_end_7:;
    return clam_6_count;
}

