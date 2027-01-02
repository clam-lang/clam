typedef int (*plain_printer)(const char *format, ...);
int say(const char *restrict format, ...);

int apply(int (*f)(int *restrict a, int *restrict b, int n));
