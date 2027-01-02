#pragma once

static inline int sum(const int *a, int *b) __attribute__((nonnull));
static inline int sum(const int *a, int *b) { return *a + *b; }

static inline int first(int a[static 2], int *b) { return b == nullptr ? a[1] : *b; }
static inline int apply(int (*f)(int) __attribute__((nonnull)), int n) { return f(n); }
