#pragma once

typedef int change(int);
typedef change *change_pointer;
typedef enum { RED, BLUE } color;

static inline int by_function(int f(int), int n) { return f(n); }
static inline int by_function_type(change f, int n) { return f(n); }
static inline int by_const_typedef(const change_pointer f, int n) { return f(n); }
static inline int by_restricted(int (*const f)(int), int n) { return f(n); }
static inline int with_enum(int (*f)(color)) { return f(BLUE); }
static inline int with_array(int (*f)(const int[2])) { return f((const int[2]){3, 4}); }
static inline int nested(int (*(*f)(int))(int)) { return f(1)(20); }
static inline int two(change f, int n, change g) { return (f ? f(n) : 100) + g(n); }
