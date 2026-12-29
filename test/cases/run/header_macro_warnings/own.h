struct inner { int x; };
struct outer { struct inner inner; int y; int z; };
static struct outer outers[4] = { { { 1 }, 2, 3 } };
static int id(int x) { return x; }
#define MIXED_SIGNS (id(3) + 1u)
#define MISSING_BRACES ((struct outer){0})
#define SET_TWICE ((struct outer){ .inner = { 7 }, .y = 1, .y = 2 })
#define PLACE (outers[id(1) - 1u])
