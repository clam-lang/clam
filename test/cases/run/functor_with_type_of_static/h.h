static int counter = 5;
static int table[4];
static int next(void) { return ++counter; }
static const typeof(counter) by_typeof = 3;
static const int by_sizeof = sizeof(counter);
#define LENGTH (sizeof(table) / sizeof(table[0]))
#define ALIGN _Alignof(typeof(counter))
#define GENERIC _Generic(counter, int: 1, default: 2)
#define GENERIC_FN _Generic(next, int (*)(void): 1, default: 2)
#define SIZE_OF_CALL sizeof(next())
#define SIZE_OF_ADDRESS sizeof(&counter)
#define TYPED ((typeof(counter))7)
static const unsigned long sizes[2] = { sizeof(table), sizeof(next()) };
static const struct { unsigned long n; } wrapped = { sizeof counter };
