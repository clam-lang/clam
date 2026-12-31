static int next(void) {
    static int n;
    return ++n;
}

static int twice(int n);
inline int twice(int n) { return 2 * n; }
