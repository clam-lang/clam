#include "clam.h"
static const char* clam_file = "globals.clm";

struct clam_array3_int;
struct clam_array3_int { int clam_0[3]; };
extern int clam_globals_count;
extern struct clam_array3_int clam_globals_table;
extern int* clam_globals_where;
extern char* clam_globals_name;
extern int clam_globals_next();
int clam_globals_count = 2;
struct clam_array3_int clam_globals_table = {{1, 2, 3}};
int* clam_globals_where = (&clam_globals_count);
char* clam_globals_name = ((char*)"clam");

int clam_globals_next() {
    int clam_0_tmp = clam_add_int(clam_globals_count, 1, 6, 21);
    clam_globals_count = clam_0_tmp;
    return clam_0_tmp;
}

