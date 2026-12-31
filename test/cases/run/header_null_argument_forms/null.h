#pragma once
#include <stdarg.h>
#include <stddef.h>

__attribute__((nonnull)) static inline int all(int *a, int *b) { return a != b; }
__attribute__((nonnull(1, 3))) static inline int first_third(int *a, int *b, int *c) { return a != c && b == 0; }
static inline int by_parameter(int *a __attribute__((nonnull))) { return a != (int *)4; }
static inline int array(int a[static 1]) { return a != (int *)4; }
__attribute__((returns_nonnull)) static inline int *gives(int *a) { return a ? a : (int *)8; }
__attribute__((nonnull(1))) static inline int variadic(const char *format, ...) { return format != (const char *)4; }
__attribute__((nonnull)) static inline int variadic_all(const char *format, ...) { return format != (const char *)4; }
typedef int (*callback)(int *) __attribute__((nonnull));
static inline int through(int (*f)(int *) __attribute__((nonnull)), int *a) { return f ? 1 : a != 0; }
__attribute__((nonnull)) static inline int takes_function(int (*f)(int *)) { return f != 0; }
static inline int plain(int *a) { return a == 0; }
__attribute__((nonnull)) void *declared(void *a);
#define NOTHING NULL
#define ZERO ((void *)0)
