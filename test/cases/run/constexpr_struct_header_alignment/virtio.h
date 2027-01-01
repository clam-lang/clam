struct desc { unsigned long addr; unsigned int len; unsigned int flags; };
typedef struct desc desc_t __attribute__((aligned(16)));
typedef struct desc packed_desc __attribute__((aligned(1)));
static inline int is(const void *p, unsigned long n) { return (unsigned long)p % n == 0; }
typedef unsigned int packed_uint __attribute__((aligned(1)));
typedef int wide __attribute__((aligned(16)));
