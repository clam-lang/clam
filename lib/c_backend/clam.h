#pragma once

/* GCC warns that a value may not fit in a bit-field, also after a check that it
   does, and that `~x == 255` is always false, which is up to the program. These
   are parts of warnings that clang has without them. */
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic ignored "-Wconversion"
#pragma GCC diagnostic ignored "-Wsign-compare"
#endif

/* C has `%p` print only a `void*`. Clam lets it print any pointer, as the systems
   that it is for pass all of them in the same way. GCC does not look for this. */
#if defined(__clang__)
#pragma clang diagnostic ignored "-Wformat-pedantic"
#endif

[[noreturn]] extern void clam_fail(const char* file, int line, int column, const char* reason);

/* The C is built with `-pedantic-errors`. An empty struct, which has size 0, is an
   extension of clang and gcc that is used on purpose, so each has `__extension__`.
   This one is the value of a `void`. */
__extension__ struct clam_void {};

/* The other extension is a line marker, as `# 7 "main.clm" 3`. It has no option of
   its own in gcc. What is between two markers is a header's, and has no warnings
   anyway. */
#if defined(__clang__)
#define CLAM_LINE_MARKERS_BEGIN \
    _Pragma("GCC diagnostic push") _Pragma("GCC diagnostic ignored \"-Wgnu-line-marker\"")
#else
#define CLAM_LINE_MARKERS_BEGIN \
    _Pragma("GCC diagnostic push") _Pragma("GCC diagnostic ignored \"-Wpedantic\"")
#endif
#define CLAM_LINE_MARKERS_END _Pragma("GCC diagnostic pop")

/* A pointer to a function of any type, on the way from one type to another. It is
   never called. */
typedef void (*clam_function)(void);

/* What a program declares `extern` has another name here than the symbol's, as
   a header can declare that too. */
#define CLAM_TEXT(x) #x
#define CLAM_PREFIX(x) CLAM_TEXT(x)
#define CLAM_SYMBOL(name) __asm__(CLAM_PREFIX(__USER_LABEL_PREFIX__) name)

/* What Clam takes for granted about the C compiler, which can be another one than
   the clang that it read the headers with. A comma in a type is always in
   parentheses, as in `int (*)(int, int)`, so a type is one argument. */
#define CLAM_CHECK_LAYOUT(T, size, alignment) \
    static_assert(sizeof(T) == size && alignof(T) == alignment, \
        "`" #T "` does not have the size " #size " and the alignment " #alignment)
#define CLAM_CHECK_LAYOUT_AT_MOST(T, size, alignment) \
    static_assert(sizeof(T) <= size && alignof(T) <= alignment, \
        "`" #T "` is larger than the size " #size " and the alignment " #alignment)
#define CLAM_CHECK_SAME_LAYOUT(A, B) \
    static_assert(sizeof(A) == sizeof(B) && alignof(A) == alignof(B), \
        "`" #A "` and `" #B "` do not have one size and alignment")
#define CLAM_CHECK_OFFSET(T, member, offset) \
    static_assert(__builtin_offsetof(T, member) == offset, \
        "`" #member "` is not at the offset " #offset " in `" #T "`")
#define CLAM_CHECK_TYPE(expression, T) \
    static_assert(_Generic(expression, T: true, default: false), \
        "`" #expression "` does not have the type `" #T "`")

/* The `const` in `const int f(void)` is no part of the type of `f`, but clang takes
   it for one. GCC has a type of its own for a function that returns in its own
   way, as glibc declares `swapcontext`. It is called as any other. */
#define CLAM_CHECK_FUNCTION(function, result, parameters) \
    static_assert(CLAM_IS_FUNCTION(&function, typeof(result), parameters), \
        "`" #function "` does not have the type `" #result #parameters "`")
#if defined(__clang__)
#define CLAM_IS_FUNCTION(pointer, T, parameters) \
    _Generic(pointer, T (*) parameters: true, \
        default: _Generic(pointer, const T (*) parameters: true, \
        default: _Generic(pointer, volatile T (*) parameters: true, \
        default: _Generic(pointer, const volatile T (*) parameters: true, \
        default: false))))
#elif __has_attribute(indirect_return)
#define CLAM_IS_FUNCTION(pointer, T, parameters) \
    _Generic(pointer, T (*) parameters: true, \
        default: _Generic(pointer, \
        T (__attribute__((indirect_return)) *) parameters: true, \
        default: false))
#else
#define CLAM_IS_FUNCTION(pointer, T, parameters) \
    _Generic(pointer, T (*) parameters: true, default: false)
#endif

/* A debugger steps over one, as over an operator. GCC has no such attribute. */
#if defined(__clang__)
#define CLAM_HELPER __attribute__((nodebug)) static inline
#else
#define CLAM_HELPER static inline
#endif

/* Where a check is in the source. */
#define CLAM_AT const char* file, int line, int column
#define CLAM_CHECK(condition, reason) \
    if (!(condition)) clam_fail(file, line, column, reason)

/* A negative count is converted to one that is too large. */
#define CLAM_EVERY(T, name) \
    CLAM_HELPER void clam_check_shift_##name(unsigned long long b, CLAM_AT) { \
        CLAM_CHECK(b < 8 * sizeof(T), "shift count out of range"); \
    } \
    CLAM_HELPER T clam_shr_##name(T a, unsigned long long b, CLAM_AT) { \
        clam_check_shift_##name(b, file, line, column); \
        return a >> b; \
    }

#define CLAM_CHECKED(T, name, op) \
    CLAM_HELPER T clam_##op##_##name(T a, T b, CLAM_AT) { \
        T result; \
        CLAM_CHECK(!__builtin_##op##_overflow(a, b, &result), "signed integer overflow"); \
        return result; \
    }
#define CLAM_SIGNED(T, name, max) \
    CLAM_EVERY(T, name) \
    CLAM_CHECKED(T, name, add) \
    CLAM_CHECKED(T, name, sub) \
    CLAM_CHECKED(T, name, mul) \
    CLAM_HELPER void clam_check_division_##name(T a, T b, CLAM_AT) { \
        CLAM_CHECK(b != 0, "division by zero"); \
        CLAM_CHECK(a != -max - 1 || b != -1, "signed integer overflow"); \
    } \
    CLAM_HELPER T clam_div_##name(T a, T b, CLAM_AT) { \
        clam_check_division_##name(a, b, file, line, column); \
        return a / b; \
    } \
    CLAM_HELPER T clam_rem_##name(T a, T b, CLAM_AT) { \
        clam_check_division_##name(a, b, file, line, column); \
        return a % b; \
    } \
    CLAM_HELPER T clam_shl_##name(T a, unsigned long long b, CLAM_AT) { \
        clam_check_shift_##name(b, file, line, column); \
        CLAM_CHECK(a >= 0, "left shift of a negative number"); \
        CLAM_CHECK(a <= max >> b, "signed integer overflow"); \
        return a << b; \
    }

#define CLAM_WRAPPING(T, name, op, symbol) \
    CLAM_HELPER T clam_##op##_##name(T a, T b, CLAM_AT) { \
        return (T)((unsigned long long)a symbol b); \
    }
#define CLAM_UNSIGNED(T, name) \
    CLAM_EVERY(T, name) \
    CLAM_WRAPPING(T, name, add, +) \
    CLAM_WRAPPING(T, name, sub, -) \
    CLAM_WRAPPING(T, name, mul, *) \
    CLAM_HELPER T clam_div_##name(T a, T b, CLAM_AT) { \
        CLAM_CHECK(b != 0, "division by zero"); \
        return a / b; \
    } \
    CLAM_HELPER T clam_rem_##name(T a, T b, CLAM_AT) { \
        CLAM_CHECK(b != 0, "division by zero"); \
        return a % b; \
    } \
    CLAM_HELPER T clam_shl_##name(T a, unsigned long long b, CLAM_AT) { \
        clam_check_shift_##name(b, file, line, column); \
        return (T)((unsigned long long)a << b); \
    }

CLAM_SIGNED(int, int, __INT_MAX__)
CLAM_SIGNED(long, long, __LONG_MAX__)
CLAM_SIGNED(long long, llong, __LONG_LONG_MAX__)
CLAM_UNSIGNED(unsigned int, uint)
CLAM_UNSIGNED(unsigned long, ulong)
CLAM_UNSIGNED(unsigned long long, ullong)

#define CLAM_STORED "the value does not fit in the bit-field"
CLAM_HELPER long long clam_stored_signed(long long value, long long min, unsigned long long max, CLAM_AT) {
    CLAM_CHECK(value >= min && (value < 0 || (unsigned long long)value <= max), CLAM_STORED);
    return value;
}
CLAM_HELPER unsigned long long clam_stored_unsigned(unsigned long long value, unsigned long long max, CLAM_AT) {
    CLAM_CHECK(value <= max, CLAM_STORED);
    return value;
}

#define CLAM_TO_INTEGER(T, F, suffix) \
    CLAM_HELPER T clam_to_integer##suffix(F value, F above, F below, CLAM_AT) { \
        CLAM_CHECK(value > above && value < below, "the value does not fit in the integer type"); \
        return (T)value; \
    }
CLAM_TO_INTEGER(long long, double, _signed)
CLAM_TO_INTEGER(unsigned long long, double, _unsigned)
CLAM_TO_INTEGER(long long, long double, _long_signed)
CLAM_TO_INTEGER(unsigned long long, long double, _long_unsigned)

#define CLAM_POSITION(name, condition, reason) \
    CLAM_HELPER unsigned long clam_##name##_unsigned(unsigned long long value, unsigned long limit, CLAM_AT) { \
        CLAM_CHECK(condition, reason); \
        return value; \
    } \
    CLAM_HELPER unsigned long clam_##name##_signed(long long value, unsigned long limit, CLAM_AT) { \
        CLAM_CHECK(value >= 0, reason); \
        return clam_##name##_unsigned((unsigned long long)value, limit, file, line, column); \
    }
CLAM_POSITION(index, value < limit, "index out of bounds")
CLAM_POSITION(slice_end, value <= limit, "the end of the slice is out of bounds")
CLAM_POSITION(slice_start, value <= limit, "the slice starts after its end")

CLAM_HELPER void* clam_present(const volatile void* pointer, CLAM_AT) {
    CLAM_CHECK(pointer, "the operand of `!` is null");
    return (void*)pointer;
}

CLAM_HELPER clam_function clam_present_function(clam_function function, CLAM_AT) {
    CLAM_CHECK(function, "the operand of `!` is null");
    return function;
}
