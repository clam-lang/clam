#pragma once
#define __nonnull(params) __attribute__((__nonnull__ params))

__attribute__((nonnull)) int all(const int *a, int n, int *b);
int first_third(int *a, int *b, int *c) __attribute__((nonnull(1, 3)));
int two_marks(int *a, int *b, int *c) __attribute__((nonnull(1))) __attribute__((nonnull(3)));
int parameter(int *a, int *b __attribute__((nonnull)));
int brackets(int *a, int *b [[gnu::nonnull]]);
[[gnu::nonnull(2)]] int brackets_before(int *a, int *b);
int as_glibc(int *a, int *b) __nonnull((2));
int later(int *a, int *b);
int later(int *a, int *b) __attribute__((nonnull(2)));
int later(int *a, int *b);
int once_each(int *a, int *b) __attribute__((nonnull(1)));
int once_each(int *a, int *b __attribute__((nonnull)));
int array(int *a, int b[static 1]);
int function(int *a, int (*f)(int)) __attribute__((nonnull(2)));
int own_type(int (*f)(int *_Nonnull a), int *_Nonnull b);
int pointer_to_function(int (*f)(int *a) __attribute__((nonnull(1))), int *a);
int variadic(const char *format, ...) __attribute__((nonnull(1, 3)));
int all_variadic(const char *format, ...) __attribute__((nonnull));
#define renamed parameter

int unmarked(int *a, int b[2]);
int text(int *a) __attribute__((deprecated("was __attribute__((nonnull(1)))")));
