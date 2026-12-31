#pragma once

__attribute__((deprecated("say \"no\" 100% of\nthe time, use `new_one`; it's {better} \\ %s %d"))) static inline int quoted(int n) { return n + 1; }
[[deprecated("C23 form")]] static inline int modern(int n) { return n + 2; }
[[deprecated]] static inline int bare(void) { return 3; }
__attribute__((deprecated("old variable"))) static const int limit = 9;
__attribute__((deprecated)) extern int counter;
typedef int old_int __attribute__((deprecated("old type")));
struct __attribute__((deprecated)) pair { int a; int b; };
enum colour { RED, GREEN __attribute__((deprecated("old enumerator"))), BLUE };
enum __attribute__((deprecated)) old_enum { ONE, TWO };
struct holder { int fresh; int stale __attribute__((deprecated("old member"))); };
#define THROUGH_MACRO quoted(1)
#define MACRO_LIMIT limit
static inline int uses_it(void) { return quoted(1) + limit; }
static inline int takes(int (*f)(int)) { return f(1); }
static inline old_int with_type(old_int n) { return n; }
static inline struct holder make(void) { return (struct holder){ 1, 2 }; }
static inline int fresh(int n) { return n; }
