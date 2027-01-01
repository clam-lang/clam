#pragma once
#if defined(__clang__)
typedef float _Float32; // as glibc has it for clang
typedef double _Float64;
#endif

struct pair { _Float32 low; _Float32 high; };
static inline _Float32 first(const _Float32 *xs) { return xs[0]; }
static inline _Float32 second(_Float32 xs[], int n) { return n > 1 ? xs[1] : 0; }
static inline void swap(_Float32 *restrict a, _Float32 *restrict b) { _Float32 t = *a; *a = *b; *b = t; }
static inline void fill(_Float32 **into, _Float32 *from) { *into = from; }
static inline _Float64 widen(const volatile _Float32 *x, _Float64 *sum) { *sum += *x; return *sum; }
static inline _Float32 low(const struct pair *pair) { return pair->low; }
static inline _Float32 sum3(_Float32 (*xs)[3]) { return (*xs)[0] + (*xs)[1] + (*xs)[2]; }
static inline _Float32 many(int n, _Float32 *x, ...) { return *x + (_Float32)n; }
static struct pair kept = { 1.5f, 2.5f };
