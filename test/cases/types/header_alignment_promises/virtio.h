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
typedef int wide __attribute__((aligned(16)));
typedef unsigned int quad[4] __attribute__((aligned(16)));
typedef desc_t desc_again;
typedef packed_uint back_to_four __attribute__((aligned(4)));
typedef packed_uint up_to_eight __attribute__((aligned(8)));
struct holder2 { char tag; desc_t inside; };
typedef struct holder2 loose_holder __attribute__((aligned(1)));
struct with_member { char tag; int high __attribute__((aligned(16))); char end; };
static struct desc raw_table[4];
static desc_t aligned_table[4];
static inline int off_wide(wide *at) { return (int)((uintptr_t)at % 16); }
static inline int off_quad(quad *at) { return (int)((uintptr_t)at % 16); }
static inline int off_eight(up_to_eight *at) { return (int)((uintptr_t)at % 8); }
static inline int off_int16(int *at) { return (int)((uintptr_t)at % 16); }
static inline struct desc by_value(void) { return (struct desc){ 1, 2, 3 }; }
