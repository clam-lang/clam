struct holder { int *restrict data; };
typedef int *restrict restricted;
static int number = 3;
static int *restrict shared = &number;
static inline int first(restricted *at) { return **at; }
static inline int in_brackets(int n, int values[restrict 2]) { return values[n]; }
static inline int each(int *restrict values[2]) { return *values[0] + *values[1]; }
