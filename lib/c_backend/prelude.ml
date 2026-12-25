let text =
  {|[[noreturn]] extern void c6_fail(const char* reason);

#define C6_CHECKED(name, builtin) \
    static inline int name(int a, int b) { \
        int result; \
        if (builtin(a, b, &result)) c6_fail("signed integer overflow"); \
        return result; \
    }
C6_CHECKED(c6_add, __builtin_sadd_overflow)
C6_CHECKED(c6_sub, __builtin_ssub_overflow)
C6_CHECKED(c6_mul, __builtin_smul_overflow)

static inline void c6_check_division(int a, int b) {
    if (b == 0) c6_fail("division by zero");
    if (a == -2147483647 - 1 && b == -1) c6_fail("signed integer overflow");
}
static inline int c6_div(int a, int b) { c6_check_division(a, b); return a / b; }
static inline int c6_rem(int a, int b) { c6_check_division(a, b); return a % b; }

static inline void c6_check_shift(int b) {
    if (b < 0 || b > 31) c6_fail("shift count out of range");
}
static inline int c6_shl(int a, int b) {
    c6_check_shift(b);
    if (a < 0) c6_fail("left shift of a negative number");
    if (a > 2147483647 >> b) c6_fail("signed integer overflow");
    return a << b;
}
static inline int c6_shr(int a, int b) { c6_check_shift(b); return a >> b; }

static inline void* c6_present(const void* pointer) {
    if (!pointer) c6_fail("the operand of `!` is null");
    return (void*)pointer;
}
|}

let runtime =
  {|#include <stdio.h>
#include <stdlib.h>

[[noreturn]] void c6_fail(const char* reason) {
    fprintf(stderr, "check failed: %s\n", reason);
    abort();
}
|}
