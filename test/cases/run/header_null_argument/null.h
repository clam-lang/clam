#pragma once

__attribute__((nonnull)) static inline int all(int *a, int *b) { return b != a; }
__attribute__((nonnull(2))) static inline int second(int *a, int *b) { return a == b; }
static inline int by_parameter(int *a __attribute__((nonnull))) { return a != (int *)4; }
