static inline int twice(int x) { return 2 * x; }
#define twice(x) 0
#define max(a, b) 0
#define word int
#define CALLED(x) x
#undef CALLED
#define CALLED 4
