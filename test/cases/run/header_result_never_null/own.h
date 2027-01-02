#pragma once

static int kept = 7;

__attribute__((returns_nonnull)) static inline int *shared(void) { return &kept; }

static inline int twice(int *p) { return 2 * *p; }

typedef int (*reader)(int *);
__attribute__((returns_nonnull)) static inline reader chosen(void) { return twice; }
