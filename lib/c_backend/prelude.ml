let text =
  {|[[noreturn]] extern void c6_fail(const char* file, int line, int column, const char* reason);

#define C6_AT int line, int column
#define C6_CHECK(condition, reason) \
    if (!(condition)) c6_fail(c6_file, line, column, reason)

#define C6_CHECKED(name, builtin) \
    static inline int name(int a, int b, C6_AT) { \
        int result; \
        C6_CHECK(!builtin(a, b, &result), "signed integer overflow"); \
        return result; \
    }
C6_CHECKED(c6_add, __builtin_sadd_overflow)
C6_CHECKED(c6_sub, __builtin_ssub_overflow)
C6_CHECKED(c6_mul, __builtin_smul_overflow)

static inline void c6_check_division(int a, int b, C6_AT) {
    C6_CHECK(b != 0, "division by zero");
    C6_CHECK(a != -2147483647 - 1 || b != -1, "signed integer overflow");
}
static inline int c6_div(int a, int b, C6_AT) {
    c6_check_division(a, b, line, column);
    return a / b;
}
static inline int c6_rem(int a, int b, C6_AT) {
    c6_check_division(a, b, line, column);
    return a % b;
}

static inline void c6_check_shift(int b, C6_AT) {
    C6_CHECK(b >= 0 && b <= 31, "shift count out of range");
}
static inline int c6_shl(int a, int b, C6_AT) {
    c6_check_shift(b, line, column);
    C6_CHECK(a >= 0, "left shift of a negative number");
    C6_CHECK(a <= 2147483647 >> b, "signed integer overflow");
    return a << b;
}
static inline int c6_shr(int a, int b, C6_AT) {
    c6_check_shift(b, line, column);
    return a >> b;
}

static inline void* c6_present(const void* pointer, C6_AT) {
    C6_CHECK(pointer, "the operand of `!` is null");
    return (void*)pointer;
}
|}

let runtime =
  {|#include <stdio.h>
#include <stdlib.h>

[[noreturn]] void c6_fail(const char* file, int line, int column, const char* reason) {
    fprintf(stderr, "%s:%d:%d: check failed: %s\n", file, line, column, reason);
    abort();
}
|}
