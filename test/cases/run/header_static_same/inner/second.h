#include <assert.h>
#include "../shared.h"
typedef struct { int value; } Second;
static int is_odd(int n);
static int is_even(int n) { return n == 0 ? 1 : is_odd(n - 1); }
static int is_odd(int n) { return n == 0 ? 0 : is_even(n - 1); }
struct hidden;
static int is_hidden(struct hidden* p) { return p == nullptr; }
static inline int count(void) {
    static int calls;
    struct { int step; } by = { 1 };
    assert(sizeof(Second) == sizeof(int));
    return calls += by.step;
}
static int second(void) { return twice(count()); }
