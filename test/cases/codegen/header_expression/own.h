static int levels[2];
static int calls;
static int next(void) { return ++calls; }
#define LEVEL (levels[1])
#define NEXT (next())
