#pragma once
#include <stdlib.h>
/* What else has an attribute in a function type, or is `noreturn`, and no pointer to a function with `noreturn`. */
static inline _Noreturn void stop_now(int code) { exit(code); }
[[noreturn]] static inline void stop_later(int code) { exit(code); }
static inline void stop_old(int code) __attribute__((noreturn));
static inline void stop_old(int code) { exit(code); }
typedef void stops(int) __attribute__((noreturn));   /* a function type, not a pointer */
static stops stop_typed;
static void stop_typed(int code) { exit(code); }
static inline void call(void (*f)(int)) { f(0); }
__attribute__((pure)) static inline int pure_one(int n) { return n; }
__attribute__((const)) static inline int const_one(int n) { return n; }
__attribute__((warn_unused_result)) static inline int must(int n) { return n; }
__attribute__((malloc)) static inline void *fresh(int n) { return malloc((unsigned long)n); }
__attribute__((cold)) static inline void rare(int n) {}
__attribute__((nothrow)) static inline void quiet(int n) {}
__attribute__((format(printf, 1, 2))) static inline int say(const char *format, ...) { return 0; }
typedef int (*formatter)(const char *format, ...) __attribute__((format(printf, 1, 2)));
typedef int (*pure_callback)(int) __attribute__((pure));
typedef void *(*allocator)(unsigned long) __attribute__((malloc));
typedef int (*must_callback)(int) __attribute__((warn_unused_result));
typedef void (*never_null)(int *) __attribute__((nonnull));
typedef void (*cold_callback)(int) __attribute__((cold));
static inline int with(formatter f, pure_callback p, allocator a, must_callback m, never_null n, cold_callback c) { return p(1) + m(2); }
