typedef int Fn(int *);
typedef Fn *Pointer;
static inline int same(int *n) { return *n; }
static inline int next(int *n) { return *n + 1; }
static inline Fn *get(void) { return next; }
