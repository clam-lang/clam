struct desc { unsigned long addr; unsigned int len; unsigned int flags; };
typedef struct desc desc_t __attribute__((aligned(16)));
struct ring { unsigned int count; desc_t all[2]; };
static desc_t one;
static desc_t table[4];
static desc_t grid[2][3];
extern desc_t shared[4];
extern desc_t shared_grid[2][3];
desc_t shared[4] = {{0, 7, 0}};
desc_t shared_grid[2][3];
static inline int off(desc_t *at) { return (int)((unsigned long)at % 16); }
