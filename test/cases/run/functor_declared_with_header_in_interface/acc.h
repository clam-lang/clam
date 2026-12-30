struct acc { int total; };
static inline int acc_add(struct acc *a, int n) { a->total += n; return a->total; }
