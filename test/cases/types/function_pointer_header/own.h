typedef int callback(int);
typedef union { int i; float f; } either;
typedef struct { void (*take)(either); int (*apply)(int); void (*close)(void); } holder;
void set(void (*f)(const void *, const void *));
extern int (* _Nonnull sure)(int);
extern void (*wide)(_Complex double);
