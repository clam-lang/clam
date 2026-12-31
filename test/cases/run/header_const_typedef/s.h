#pragma once
/* A table that is filled in once: the typedef itself is `const`. */
typedef const struct { int a; int cells[2]; } entry;
static inline int entry_sum(entry e) { return e.a + e.cells[1]; }
