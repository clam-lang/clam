typedef int callback(int);
typedef int (*variadic)(const char *restrict, ...);
typedef struct pair { int a, b; struct pair (*flip)(struct pair); } pair;
typedef struct ops { const char *name; int (*apply)(int); void (*close)(struct ops *); } ops;
