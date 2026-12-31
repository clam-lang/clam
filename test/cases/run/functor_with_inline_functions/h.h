#define HELPER static inline
#define ALWAYS __attribute__((always_inline))
static inline int two_steps(int n);
static inline int two_steps(int n) { return n + 1; }
static int later_inline(int n);
static inline int later_inline(int n) { return n + 2; }
static __inline__ int gnu_spelled(int n) { return n + 3; }
static __inline int ms_spelled(int n) { return n + 4; }
ALWAYS static inline int always(int n) { return n + 5; }
static inline __attribute__((unused)) int unused(int n) { return n + 6; }
HELPER int by_macro(int n) { return n + 7; }
inline static int swapped(int n) { return n + 8; }
static const inline int qualified(int n) { return n + 9; }
[[maybe_unused]] static inline int with_c23(int n) { return n + 10; }
static inline int with_local(void) { static const int k = 3; return k; }
extern int puts(const char*);
#define TWICE(n) two_steps(two_steps(n))
#define THREE two_steps(2)
static int (*const through)(int) = two_steps;
static __attribute__((always_inline)) int only_attribute(int n) { return n + 11; }
static int plain(int n) { return n + 12; }
static int forward(int n);
static int forward(int n) { return n + 13; }
typedef int (*op)(int);
static const op ops[2] = { two_steps, later_inline };
static const op bad_ops[2] = { two_steps, plain };
