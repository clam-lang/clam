#pragma once

__attribute__((nonnull(2))) static inline int second(int *a, int *b) { return a == b; }
__attribute__((nonnull(2))) static inline int other(int *a, int *b) { return a != b; }
