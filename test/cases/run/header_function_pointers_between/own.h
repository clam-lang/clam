#pragma once

typedef int (*visit)(int *);
struct ops { int (*read)(int *); };
static inline int twice(int *n) { return *n * 2; }
static inline int apply(int (*f)(int *), int *n) { return f(n); }
static inline visit pick(void) { return twice; }
