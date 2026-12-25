static int variadic(int n, ...) { return n; }
static long double real(void) { return 1; }
static volatile int changing;
struct unknown;
static struct unknown* unknown(void) { return 0; }
static const int fixed = 3;
#define ARRAY ((int[]){ 1, 2 })
#define REAL real()
#define NOT_AN_EXPRESSION int
#define NOTHING ((void)0)
#define UNKNOWN (*unknown())
#define FIXED (fixed)
#define WIDE L"wide"
#define SPLIT "a\0b"
#define BITS ((struct { int a : 3; }){ 1 })
#define NUMBER (variadic(1))
#define NOT_CONSTANT ((struct { int a; }){ variadic(1) })
struct bits { int low : 3; };
static struct bits bits;
#define LOW bits.low
