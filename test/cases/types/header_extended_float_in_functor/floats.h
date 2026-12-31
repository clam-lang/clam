#pragma once
/* As glibc has it for clang. For GCC this is a type of its own. */
#if defined(__clang__)
typedef float _Float32;
#endif
typedef _Float32 real;

static inline _Float32 half(_Float32 x) { return x / 2; }
static inline void store(real *into, _Float32 x[2]) { *into = x[1]; }
static inline _Float32 *same(_Float32 *x) { return x; }
static inline float apply(_Float32 (*f)(_Float32), float x) { return f(x); }
static _Float32 level = 1;
struct pair { _Float32 first; int second; };
#define LEVEL (level)
