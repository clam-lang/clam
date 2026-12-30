struct point {
    int x;
    int y;
};

static int counter = 5;
static const int limit = 9;
static const struct point origin = {1, 2};
static const char* const names[2] = {"a", "bc"};

#define BEFORE (limit - 1)

static inline int doubled(int n) {
    return n * 2;
}
