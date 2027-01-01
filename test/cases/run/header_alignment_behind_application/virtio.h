struct desc { unsigned long addr; unsigned int len; unsigned int flags; };
typedef struct desc desc_t __attribute__((aligned(16)));
static inline int is_aligned(const desc_t *at) { return (unsigned long)at % 16 == 0; }
