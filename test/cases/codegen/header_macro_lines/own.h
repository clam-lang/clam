static int calls;
static int next(void) { return ++calls; }
#define NEXT (next() + 1u)
#define CALLS (*(&calls))
