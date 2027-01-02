struct point {
    int x;
    int y;
};

static int counter = 5;
static const int limit = 9;

#define LIMIT_MACRO 7

static inline int doubled(int n) {
    return n * 2;
}
