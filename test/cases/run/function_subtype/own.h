#pragma once

#include <stddef.h>

struct desc { unsigned long addr; unsigned int len; unsigned int flags; };
typedef struct desc more_t __attribute__((aligned(16)));
typedef struct desc less_t __attribute__((aligned(4)));

static inline int c_own(struct desc *p) { return (int)p->len; }
static inline int c_less(less_t *p) { return (int)p->len; }
static inline int c_plain(int *a, int *b) { return *a + *b; }
static inline more_t *c_more(more_t *p) { return p; }

static inline int c_call(int (*f)(more_t *), more_t *p) { return f(p); }

// C has one type for each pair, so a call through the other one is defined
static_assert(_Generic(&c_own, int (*)(more_t *): 1, default: 0));
static_assert(_Generic(&c_less, int (*)(struct desc *): 1, default: 0));
static_assert(_Generic(&c_plain, int (*)(int *restrict, int *restrict): 1, default: 0));
static_assert(_Generic(&c_more, struct desc *(*)(more_t *): 1, default: 0));
static_assert(_Generic(&c_call, int (*)(int (*)(struct desc *), more_t *): 1, default: 0));

// And two for these, which are errors in Clam
static_assert(!_Generic(&c_plain, int (*)(const int *, int *): 1, default: 0));
static_assert(!_Generic(&c_plain, int (*)(void *, int *): 1, default: 0));
