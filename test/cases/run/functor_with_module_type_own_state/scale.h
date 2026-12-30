#define SCALE 3
struct acc { int total; unsigned odd : 1; };
static inline int scale(int n) { return n * SCALE; }
