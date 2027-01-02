__attribute__((returns_nonnull)) char *name(void);
[[gnu::returns_nonnull]] char *title(void);
char *_Nonnull label(void);
__attribute__((returns_nonnull, nonnull)) char *both(char *p);

// One declaration that says so is enough, in either order
int *first(void);
int *first(void) __attribute__((returns_nonnull));
int *_Nonnull second(void);
int *second(void);

// The result of `chosen` is never null, and that of `*chosen()` may be
typedef int *(*reader)(void);
__attribute__((returns_nonnull)) reader chosen(void);

char *maybe(void);
__attribute__((nonnull)) char *other(char *p);
__attribute__((deprecated("was __attribute__((returns_nonnull))"))) char *old(void);
