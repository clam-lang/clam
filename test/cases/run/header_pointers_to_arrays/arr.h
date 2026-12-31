#pragma once

typedef int row[3];
static inline void fill(int (*out)[3], int from) { for (int i = 0; i < 3; i++) (*out)[i] = from + i; }
static inline int sum(const int (*in)[3]) { return (*in)[0] + (*in)[1] + (*in)[2]; }
static inline int sum_rows(int (*rows)[2][3]) { int s = 0; for (int i = 0; i < 2; i++) for (int j = 0; j < 3; j++) s += (*rows)[i][j]; return s; }
static inline int each(int (*visit)(int (*)[3]), int (*at)[3]) { return visit(at); }
static inline int (*whole(int *first))[3] { return (int (*)[3])first; }
struct grid { int cells[2][3]; int (*top)[3]; };
static inline int corner(struct grid *g) { return g->cells[1][2] + (*g->top)[0]; }
extern int table[3];
int table[3] = { 7, 8, 9 };
static inline int (*table_at(void))[3] { return &table; }
