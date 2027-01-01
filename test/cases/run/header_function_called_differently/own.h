#pragma once
/* Calling conventions are a part of the type too. */
#if defined(__x86_64__)
#define OTHER __attribute__((ms_abi))
#else
#define OTHER __attribute__((aarch64_vector_pcs))
#endif

typedef int (*other_callback)(int) OTHER;
static inline int call_other(other_callback f) { return f(1); }
static inline int plain(int (*f)(int)) { return f(2); }
static inline OTHER int other_convention(int n) { return n; }
