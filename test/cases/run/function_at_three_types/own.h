#pragma once

struct desc { unsigned long addr; unsigned int len; unsigned int flags; };
typedef struct desc more_t __attribute__((aligned(16)));
typedef struct desc most_t __attribute__((aligned(64)));
typedef struct desc less_t __attribute__((aligned(4)));
