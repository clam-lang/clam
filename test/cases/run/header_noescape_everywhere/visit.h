#pragma once
/* Clang's -fsanitize=function compares the names of the types of a call through a
   pointer. Here they differ in the `noescape`. */
#define NAMES_NOT_COMPARED __attribute__((no_sanitize("function")))

typedef int visit(__attribute__((noescape)) int *at);
typedef int visit2(int n, __attribute__((noescape)) int *at, __attribute__((noescape)) int *other);
struct table { visit *first; int n; visit2 *second; visit *third; };
static visit *held;
static inline NAMES_NOT_COMPARED int call(visit *f, int *at) { return f(at); }
static inline NAMES_NOT_COMPARED int call2(visit2 *f, visit *g, int *at) { return f(1, at, at) + g(at); }
static inline visit *same(visit *f) { return f; }
static inline NAMES_NOT_COMPARED int many(int a, int b, int c, visit *f, int d, visit2 *g, int *at) { return a + b + c + d + f(at) + g(0, at, at); }
