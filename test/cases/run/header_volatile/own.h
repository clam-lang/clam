typedef volatile int shared[2];
struct registers { volatile unsigned ready : 1; volatile int count; int plain; };
static struct registers device;
static volatile int changing = 3;
static inline int sum(volatile int values[]) { return values[0] + values[1]; }
static inline int sum_shared(shared values) { return sum(values); }
static inline int read(const volatile int *at) { return *at; }
static inline volatile struct registers *mapped(void) { return &device; }
#define COUNT mapped()->count
