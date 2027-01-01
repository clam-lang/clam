#pragma once
#include <stdint.h>
struct desc { unsigned long addr; unsigned int len; unsigned int flags; };    // 16 bytes, aligned to 8
typedef struct desc desc_t __attribute__((aligned(16)));
typedef unsigned int packed_uint __attribute__((aligned(1)));
typedef desc_t *desc_pointer;
typedef int (*desc_callback)(desc_t *);
struct ring { unsigned int count; desc_t *first; };
union either { desc_t aligned; struct desc plain; };
// how far `at` is from a multiple of 16: 0 if the promise of its type is true
static inline int off(desc_t *at) { return (int)((uintptr_t)at % 16); }
static inline int off_plain(struct desc *at) { return (int)((uintptr_t)at % 16); }
static inline int call(desc_callback f, struct desc *at) { return f((desc_t *)at); }
