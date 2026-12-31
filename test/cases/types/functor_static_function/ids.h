static int next(void) {
    static int n;
    return ++n;
}
#define NEXT next()

static int (*const step)(void) = next;

static int with_prototype(void);
int with_prototype(void) { return 1; }

static int declared_inline(void);
inline int declared_inline(void) { return 2; }

static inline int defined_plainly(void);
static int defined_plainly(void) { return 3; }

static inline int twice(int n) { return 2 * n; }
