#pragma once

typedef int (*visit)(int *);
typedef int plain_function(int);
struct ops { int (*read)(int *); visit again; };
static int (*kept)(int *);

static inline int twice(int *n) { return *n * 2; }
static inline int by_typedef(visit f, int *n) { return f(n); }
static inline int by_function_type(plain_function f, int n) { return f(n); }
static inline int by_function_declarator(int f(int), int n) { return f(n); }
static inline int qualified(int (*const f)(int *restrict), int *n) { return f(n); }
static inline int restricted(int (*restrict_free)(const int *restrict, volatile int *), int *n) { return restrict_free(n, n); }
static inline int callback_of_callback(int (*f)(int (*)(int *), int *), int *n) { return f(twice, n); }
static inline int in_array(int (*fs[2])(int *), int *n) { return fs[0](n) + fs[1](n); }
static inline int through_pointer(int (**f)(int *), int *n) { return (*f)(n); }
static inline int two(int (*f)(int *), int n, int (*g)(int)) { return f(&n) + g(n); }
static inline int (*returning(int (*f)(int *)))(int *) { return f; }
static inline int in_struct(struct ops ops, int *n) { return ops.read(n) + ops.again(n); }
static inline int in_struct_pointer(const struct ops *ops, int *n) { return ops->read(n); }
static inline void keep(int (*f)(int *)) { kept = f; }
static inline int call_kept(int *n) { return kept(n); }
static inline int with_void(void (*f)(void)) { f(); return 1; }
static inline int old_style(int (*f)(), int n) { return f(); }
