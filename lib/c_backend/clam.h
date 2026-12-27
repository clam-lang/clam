#pragma once

/* GCC warns that a value may not fit in a bit-field, also after a check that it
   does, and that `~x == 255` is always false, which is up to the program. These
   are parts of warnings that clang has without them. */
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic ignored "-Wconversion"
#pragma GCC diagnostic ignored "-Wsign-compare"
#endif

/* The name of the source. A module's C gives it a value after it includes this. */
static const char* clam_file;

[[noreturn]] extern void clam_fail(const char* file, int line, int column, const char* reason);

/* The value of a `void`, which has size 0. That is an extension of clang and gcc. */
struct clam_void {};

/* A pointer to a function of any type, which a call converts back. */
typedef void (*clam_function)();

/* What a program declares `extern` has another name here than the symbol's, as
   a header can declare that too. */
#define CLAM_TEXT(x) #x
#define CLAM_PREFIX(x) CLAM_TEXT(x)
#define CLAM_SYMBOL(name) __asm__(CLAM_PREFIX(__USER_LABEL_PREFIX__) name)

/* The place, for one read or write that is `volatile`. It is variadic as a place
   can have a comma in it, as in `*(struct S){p, 1}.q`. */
#define CLAM_VOLATILE(...) (*(volatile typeof(__VA_ARGS__)*)&(__VA_ARGS__))

#define CLAM_AT int line, int column
#define CLAM_CHECK(condition, reason) \
    if (!(condition)) clam_fail(clam_file, line, column, reason)

/* A negative count is converted to one that is too large. */
#define CLAM_EVERY(T, name) \
    static inline void clam_check_shift_##name(unsigned long long b, CLAM_AT) { \
        CLAM_CHECK(b < 8 * sizeof(T), "shift count out of range"); \
    } \
    static inline T clam_shr_##name(T a, unsigned long long b, CLAM_AT) { \
        clam_check_shift_##name(b, line, column); \
        return a >> b; \
    }

#define CLAM_CHECKED(T, name, op) \
    static inline T clam_##op##_##name(T a, T b, CLAM_AT) { \
        T result; \
        CLAM_CHECK(!__builtin_##op##_overflow(a, b, &result), "signed integer overflow"); \
        return result; \
    }
#define CLAM_SIGNED(T, name, max) \
    CLAM_EVERY(T, name) \
    CLAM_CHECKED(T, name, add) \
    CLAM_CHECKED(T, name, sub) \
    CLAM_CHECKED(T, name, mul) \
    static inline void clam_check_division_##name(T a, T b, CLAM_AT) { \
        CLAM_CHECK(b != 0, "division by zero"); \
        CLAM_CHECK(a != -max - 1 || b != -1, "signed integer overflow"); \
    } \
    static inline T clam_div_##name(T a, T b, CLAM_AT) { \
        clam_check_division_##name(a, b, line, column); \
        return a / b; \
    } \
    static inline T clam_rem_##name(T a, T b, CLAM_AT) { \
        clam_check_division_##name(a, b, line, column); \
        return a % b; \
    } \
    static inline T clam_shl_##name(T a, unsigned long long b, CLAM_AT) { \
        clam_check_shift_##name(b, line, column); \
        CLAM_CHECK(a >= 0, "left shift of a negative number"); \
        CLAM_CHECK(a <= max >> b, "signed integer overflow"); \
        return a << b; \
    }

#define CLAM_WRAPPING(T, name, op, symbol) \
    static inline T clam_##op##_##name(T a, T b, CLAM_AT) { \
        return (T)((unsigned long long)a symbol b); \
    }
#define CLAM_UNSIGNED(T, name) \
    CLAM_EVERY(T, name) \
    CLAM_WRAPPING(T, name, add, +) \
    CLAM_WRAPPING(T, name, sub, -) \
    CLAM_WRAPPING(T, name, mul, *) \
    static inline T clam_div_##name(T a, T b, CLAM_AT) { \
        CLAM_CHECK(b != 0, "division by zero"); \
        return a / b; \
    } \
    static inline T clam_rem_##name(T a, T b, CLAM_AT) { \
        CLAM_CHECK(b != 0, "division by zero"); \
        return a % b; \
    } \
    static inline T clam_shl_##name(T a, unsigned long long b, CLAM_AT) { \
        clam_check_shift_##name(b, line, column); \
        return (T)((unsigned long long)a << b); \
    }

CLAM_SIGNED(int, int, __INT_MAX__)
CLAM_SIGNED(long, long, __LONG_MAX__)
CLAM_SIGNED(long long, llong, __LONG_LONG_MAX__)
CLAM_UNSIGNED(unsigned int, uint)
CLAM_UNSIGNED(unsigned long, ulong)
CLAM_UNSIGNED(unsigned long long, ullong)

#define CLAM_STORED "the value does not fit in the bit-field"
static inline long long clam_stored_signed(long long value, long long min, unsigned long long max, CLAM_AT) {
    CLAM_CHECK(value >= min && (value < 0 || (unsigned long long)value <= max), CLAM_STORED);
    return value;
}
static inline unsigned long long clam_stored_unsigned(unsigned long long value, unsigned long long max, CLAM_AT) {
    CLAM_CHECK(value <= max, CLAM_STORED);
    return value;
}

#define CLAM_TO_INTEGER(T, F, suffix) \
    static inline T clam_to_integer##suffix(F value, F above, F below, CLAM_AT) { \
        CLAM_CHECK(value > above && value < below, "the value does not fit in the integer type"); \
        return (T)value; \
    }
CLAM_TO_INTEGER(long long, double, _signed)
CLAM_TO_INTEGER(unsigned long long, double, _unsigned)
CLAM_TO_INTEGER(long long, long double, _long_signed)
CLAM_TO_INTEGER(unsigned long long, long double, _long_unsigned)

#define CLAM_POSITION(name, condition, reason) \
    static inline unsigned long clam_##name##_unsigned(unsigned long long value, unsigned long limit, CLAM_AT) { \
        CLAM_CHECK(condition, reason); \
        return value; \
    } \
    static inline unsigned long clam_##name##_signed(long long value, unsigned long limit, CLAM_AT) { \
        CLAM_CHECK(value >= 0, reason); \
        return clam_##name##_unsigned((unsigned long long)value, limit, line, column); \
    }
CLAM_POSITION(index, value < limit, "index out of bounds")
CLAM_POSITION(slice_end, value <= limit, "the end of the slice is out of bounds")
CLAM_POSITION(slice_start, value <= limit, "the slice starts after its end")

static inline void* clam_present(const void* pointer, CLAM_AT) {
    CLAM_CHECK(pointer, "the operand of `!` is null");
    return (void*)pointer;
}
