static int counter = 5;
static int table[2] = {1, 2};
static struct {
    int x;
} pair;
static int* const at = &counter;
static const int limit = 9;

#define COUNTER counter
#define SECOND table[1]
#define NEXT (counter + 1)
#define BEFORE (limit - 1)

static inline int doubled(int n) {
    return n * 2;
}
