#include <float.h>
static long double literal_0(void) { return 0.1L; }
static long double literal_1(void) { return 3.14159265358979323846264338327950288L; }
static long double literal_2(void) { return 1.00000000000000000005421010862427522L; }
static long double literal_3(void) { return 0x1.8p-3L; }
static long double literal_4(void) { return 0x1.00000000000000018p0L; }
static long double literal_5(void) { return 123456789012345678901234567890.0L; }
static long double literal_6(void) { return 4.9e-324L; }
static long double literal_7(void) { return 1e-320L; }
static long double folded_0(void) { return 1.0L / 3.0L; }
static long double folded_1(void) { return 0.1L + 0.2L; }
static long double folded_2(void) { return 0.1L * 0.7L; }
static long double folded_3(void) { return 1.0L - 1e-19L; }
static long double folded_4(void) { return -0.1L / 0.3L; }
static long double folded_5(void) { return 1e-300L * 1e-20L; }
static long double from_integer(void) { return 18446744073709551615ull; }
struct both { char before; long double value; char after; };
static struct both swapped(struct both b) { return (struct both){ b.after, -b.value, b.before }; }
static long double applied(long double f(long double), long double x) { return f(x); }
extern long double sqrtl(long double);
#define WIDEST LDBL_MAX
#define DIGITS LDBL_MANT_DIG
