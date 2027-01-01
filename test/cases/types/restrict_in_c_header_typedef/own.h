typedef int (*printer)(const char *restrict format, ...);
typedef int (*plain_printer)(const char *format, ...);
int say(const char *restrict format, ...);
typedef int copier(char *restrict to, const char *restrict from);

struct ops {
    int (*copy)(char *restrict to, const char *restrict from);
    int (*loose)(char *to, const char *from);
};

int apply(int (*f)(char *restrict to, const char *restrict from));

int twice(int (*f)(char *restrict to));
int twice(int (*f)(char *to));
