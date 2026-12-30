struct pair {
    int first;
    int second;
};

struct fixed {
    const int first;
    const int second;
};

enum color {
    RED,
    GREEN
};

static int counter = 5;
static enum color shade = GREEN;
static struct pair pair = {1, 2};
static int table[3] = {1, 2, 3};
static const int limits[2] = {1, 2};
static const struct pair origin = {1, 2};
static struct fixed fixed = {1, 2};
static const char* const name = "state";
static const char* title = "state";
static int* const at = &counter;
static int* const* const at_twice = &at;
static int* const unnamed = (int[]){1, 2};
static const int* const unnamed_const = (const int[]){1, 2};
extern int shared;
static int* const at_shared = &shared;

#define COUNTER counter
#define SECOND table[1]
#define NEXT (counter + 1)

static inline int doubled(int n) {
    return n * 2;
}
