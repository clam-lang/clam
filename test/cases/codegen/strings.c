#include "clam.h"
static const char* clam_file = "strings.clm";

struct clam_slice_char;
struct clam_slice_char { char* clam_0; unsigned long clam_1; };
extern char* clam_strings_c_string();
extern struct clam_slice_char clam_strings_slice();
extern char clam_strings_first(struct clam_slice_char);

char* clam_strings_c_string() {
    return ((char*)"a\012\"b\"");
}

struct clam_slice_char clam_strings_slice() {
    struct clam_slice_char clam_0_tmp = (struct clam_slice_char){((char*)"abc"), 3UL};
    return clam_0_tmp;
}

char clam_strings_first(struct clam_slice_char clam_1_s) {
    unsigned long clam_2_tmp = clam_index_signed(0, clam_1_s.clam_1, 3, 38);
    return clam_1_s.clam_0[clam_2_tmp];
}

