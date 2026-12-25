let text =
  {|[[noreturn]] extern void c6_fail(const char* file, int line, int column, const char* reason);

/* A pointer to a function of any type, which a call converts back. */
typedef void (*c6_function)();

#define C6_AT int line, int column
#define C6_CHECK(condition, reason) \
    if (!(condition)) c6_fail(c6_file, line, column, reason)

#define C6_EVERY(T, name) \
    static inline void c6_check_shift_##name(T b, C6_AT) { \
        C6_CHECK(b >= 0 && b < (T)(8 * sizeof(T)), "shift count out of range"); \
    } \
    static inline T c6_shr_##name(T a, T b, C6_AT) { \
        c6_check_shift_##name(b, line, column); \
        return a >> b; \
    }

#define C6_CHECKED(T, name, op) \
    static inline T c6_##op##_##name(T a, T b, C6_AT) { \
        T result; \
        C6_CHECK(!__builtin_##op##_overflow(a, b, &result), "signed integer overflow"); \
        return result; \
    }
#define C6_SIGNED(T, name, max) \
    C6_EVERY(T, name) \
    C6_CHECKED(T, name, add) \
    C6_CHECKED(T, name, sub) \
    C6_CHECKED(T, name, mul) \
    static inline void c6_check_division_##name(T a, T b, C6_AT) { \
        C6_CHECK(b != 0, "division by zero"); \
        C6_CHECK(a != -max - 1 || b != -1, "signed integer overflow"); \
    } \
    static inline T c6_div_##name(T a, T b, C6_AT) { \
        c6_check_division_##name(a, b, line, column); \
        return a / b; \
    } \
    static inline T c6_rem_##name(T a, T b, C6_AT) { \
        c6_check_division_##name(a, b, line, column); \
        return a % b; \
    } \
    static inline T c6_shl_##name(T a, T b, C6_AT) { \
        c6_check_shift_##name(b, line, column); \
        C6_CHECK(a >= 0, "left shift of a negative number"); \
        C6_CHECK(a <= max >> b, "signed integer overflow"); \
        return a << b; \
    }

#define C6_WRAPPING(T, name, op, symbol) \
    static inline T c6_##op##_##name(T a, T b, C6_AT) { \
        return (T)((unsigned long long)a symbol b); \
    }
#define C6_UNSIGNED(T, name) \
    C6_EVERY(T, name) \
    C6_WRAPPING(T, name, add, +) \
    C6_WRAPPING(T, name, sub, -) \
    C6_WRAPPING(T, name, mul, *) \
    static inline T c6_div_##name(T a, T b, C6_AT) { \
        C6_CHECK(b != 0, "division by zero"); \
        return a / b; \
    } \
    static inline T c6_rem_##name(T a, T b, C6_AT) { \
        C6_CHECK(b != 0, "division by zero"); \
        return a % b; \
    } \
    static inline T c6_shl_##name(T a, T b, C6_AT) { \
        c6_check_shift_##name(b, line, column); \
        return (T)((unsigned long long)a << b); \
    }

#ifdef __CHAR_UNSIGNED__
C6_UNSIGNED(char, char)
#else
C6_SIGNED(char, char, __SCHAR_MAX__)
#endif
C6_SIGNED(signed char, schar, __SCHAR_MAX__)
C6_SIGNED(short, short, __SHRT_MAX__)
C6_SIGNED(int, int, __INT_MAX__)
C6_SIGNED(long, long, __LONG_MAX__)
C6_SIGNED(long long, llong, __LONG_LONG_MAX__)
C6_UNSIGNED(unsigned char, uchar)
C6_UNSIGNED(unsigned short, ushort)
C6_UNSIGNED(unsigned int, uint)
C6_UNSIGNED(unsigned long, ulong)
C6_UNSIGNED(unsigned long long, ullong)

#define C6_FITS(condition) C6_CHECK(condition, "the operand of `#narrow` does not fit")
#define C6_IN_RANGE(name, reason) \
    static inline long long c6_##name##_signed(long long value, long long min, unsigned long long max, C6_AT) { \
        C6_CHECK(value >= min && (value < 0 || (unsigned long long)value <= max), reason); \
        return value; \
    } \
    static inline unsigned long long c6_##name##_unsigned(unsigned long long value, unsigned long long max, C6_AT) { \
        C6_CHECK(value <= max, reason); \
        return value; \
    }
C6_IN_RANGE(narrow, "the operand of `#narrow` does not fit")
C6_IN_RANGE(stored, "the value does not fit in the bit-field")

#define C6_TO_INTEGER(T, F, suffix) \
    static inline T c6_trunc##suffix(F value, F above, F below, C6_AT) { \
        C6_CHECK(value > above && value < below, "the operand of `#trunc` does not fit"); \
        return (T)value; \
    } \
    static inline T c6_exact##suffix(F value, F above, F below, C6_AT) { \
        C6_FITS(value > above && value < below && (F)(T)value == value); \
        return (T)value; \
    }
C6_TO_INTEGER(long long, double, _signed)
C6_TO_INTEGER(unsigned long long, double, _unsigned)
C6_TO_INTEGER(long long, long double, _long_signed)
C6_TO_INTEGER(unsigned long long, long double, _long_unsigned)

#define C6_POSITION(name, condition, reason) \
    static inline unsigned long c6_##name##_unsigned(unsigned long long value, unsigned long limit, C6_AT) { \
        C6_CHECK(condition, reason); \
        return value; \
    } \
    static inline unsigned long c6_##name##_signed(long long value, unsigned long limit, C6_AT) { \
        C6_CHECK(value >= 0, reason); \
        return c6_##name##_unsigned(value, limit, line, column); \
    }
C6_POSITION(index, value < limit, "index out of bounds")
C6_POSITION(slice_end, value <= limit, "the end of the slice is out of bounds")
C6_POSITION(slice_start, value <= limit, "the slice starts after its end")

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
