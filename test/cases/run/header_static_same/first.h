#include "shared.h"
#define FIRST 1
struct hidden { int value; };
static int first(void) { return twice(FIRST); }
