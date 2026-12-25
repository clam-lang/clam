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
    return (struct clam_slice_char){((char*)"abc"), 3UL};
}

char clam_strings_first(struct clam_slice_char clam_0_s) {
    return clam_0_s.clam_0[clam_index_signed(0, clam_0_s.clam_1, 3, 38)];
}

