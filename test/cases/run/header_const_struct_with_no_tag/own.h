#pragma GCC system_header

/* The `const` is on the variable, and not on the struct. */
static const struct { int n; } first = { 1 };
/* To C, this is a function that gives an `int`. */
static const int next(int n) { return n + 1; }
