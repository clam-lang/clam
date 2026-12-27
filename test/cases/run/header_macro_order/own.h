static int calls;
static int slots[4];
static int next(void) { return ++calls; }
#define SLOT (slots[next()])
#define NEXT next()
