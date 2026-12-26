#define GUARD
#define MAX(a, b) ((a) > (b) ? (a) : (b))
#define NO_PARAMETERS() 1
#define ANY(...) 1
#define TYPE int
#define BLOCK do { } while (0)
#define BEGIN {
#define CALLS_MAX MAX(1, 2)
#define GONE(x) x
#undef GONE
#define ALSO_GONE int
#undef ALSO_GONE
struct tag { int a; };
#define tag(x) x
