typedef const int constant;
typedef const int constant_row[3];

union number {
    const int a;
    const long b;
};

static int counter = 5;

// Each C file has a copy of these too, with the same value.
static constant number = 1;
static constant_row row = {1, 2, 3};
static const union number either = {1};
static const volatile int const_volatile = 1;
static const int* const literal = (const int[]){1, 2};
static char* const text = "abc";
static int (*const no_function)(int);
static const int limit = 9;
static const int* const to_limit = &limit;
__attribute__((weak)) int external = 6;
static int* const to_external = &external;

// The operand of `sizeof` is not evaluated.
static const int size = sizeof(counter);
static const typeof(counter) typed = 1;
static const struct {
    unsigned long bytes;
    const char* name;
} sized = {sizeof counter, "counter"};

#define SIZE ((int)sizeof(counter))
#define SIZE_AND_LIMIT (doubled(limit) + (int)sizeof(counter))

static inline int doubled(int n) {
    return n * 2;
}
