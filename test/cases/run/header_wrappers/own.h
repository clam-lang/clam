#include <stddef.h>
#include <stdlib.h>
struct pair { int a, b; };
static int counter;
static int next(void) { return ++counter; }
static inline struct pair swapped(struct pair p, int (*f)(int), int by[2]) {
    return (struct pair){ f(p.b) + by[0], p.a + by[1] };
}
static inline void add(int n) { counter += n; }
static const int limits[3] = { 7, 8, 9 };
static int first_variadic(int n, ...) { return n; }
_Thread_local extern int per_thread;
#ifdef __APPLE__
int renamed_abs(int) __asm__("_abs");
#else
int renamed_abs(int) __asm__("abs");
#endif

#define NAME "own" " header"
#define PARENTHESIZED (("in parentheses"))
#define EMPTY ""
#define ESCAPES "\a\b\f\n\r\t\v\\\"\x01\xff\0z\?\0331é"
#define NOTHING ((void*)0)
#define COUNTER counter
#define NEXT next()
#define LAST limits[2]
#define PAIR ((struct pair){ 4, 5 })
#define ORIGIN_A PAIR.a
#define NEGATE(x) (-(x))
#define NEGATED NEGATE(NEXT)
#define ADDRESS (&counter)
#define FAILED ((void*)-1)
#define HANDLER ((int (*)(int))0)
#define ABS abs
#define THROUGH (*abs)
