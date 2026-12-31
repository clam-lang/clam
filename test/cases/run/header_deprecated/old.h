#pragma once

__attribute__((deprecated("use `next`"))) static inline int following(int n) { return n + 1; }
__attribute__((deprecated)) static inline int before(int n) { return n - 1; }
__attribute__((deprecated)) static const int limit = 9;
struct __attribute__((deprecated)) pair { int a; int b; };
static inline int next(int n) { return n + 1; }
static inline int sum(struct pair *pair) { return pair->a + pair->b; }
static inline int apply(int (*f)(int), int n) { return f(n); }
