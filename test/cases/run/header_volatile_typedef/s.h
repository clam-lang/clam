#pragma once
typedef volatile struct { int status; int data[2]; } reg;
static inline int reg_sum(reg r) { return r.status + r.data[1]; }
