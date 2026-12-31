#pragma once
typedef int (*printer)(const char *restrict, int *restrict *);
struct ops { int (*copy)(char *restrict to, const char *restrict from); int n; };
int first(int *restrict out, int n);
int first(int *out, int n);
static inline int both(int *restrict a, int *restrict b) { return *a + *b; }
static inline int apply(int (*f)(int *restrict, int *restrict), int *a, int *b) { return f(a, b); }
static inline int bracket(int n, char *const argv[restrict]) { return argv[0][0] + n; }
static inline int (*give(void))(int *restrict, int *restrict) { return both; }
int first(int *out, int n) { return *out + n; }
