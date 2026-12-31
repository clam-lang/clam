#ifdef BIG
static const int limit = 100;
static int counter = 50;
typedef struct { long a; long b; } pair;
#else
static const int limit = 1;
static int counter = 5;
typedef struct { int a; } pair;
#endif
