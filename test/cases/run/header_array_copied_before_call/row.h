#pragma once
struct row { int cells[3]; int n; };
struct pair { int first[3]; int second[3]; };
static inline int sum3(const int *cells) { return cells[0] + 10 * cells[1] + 100 * cells[2]; }
