#define LIMIT 10
typedef int Key;
static inline int f(Key key) { return key + LIMIT; }
__attribute__((weak)) int counter = 5;
