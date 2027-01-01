struct desc { unsigned long addr; unsigned int len; };
typedef struct desc desc_t __attribute__((aligned(16)));
typedef struct desc packed_desc __attribute__((aligned(1)));
typedef unsigned int packed_uint __attribute__((aligned(1)));
void publish(desc_t *first);
