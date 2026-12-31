#pragma once
#include <stddef.h>

/* What real headers do that is not standard C. */
typedef struct { int x; struct { int y; int z; }; } with_unnamed;
struct flexible { int n; int data[0]; };
struct empty {};
enum big { BIG = 0x7fffffffffffffffLL };
typedef __typeof__(int) my_int;
__extension__ typedef long long my_long;
typedef unsigned __int128 wide;
struct bits { unsigned long a : 40; unsigned char b : 3; };
#define MAX(a, b) ({ __typeof__(a) a_ = (a); __typeof__(b) b_ = (b); a_ > b_ ? a_ : b_; })
#define OR_DEFAULT(a) ((a) ?: 7)
#define BINARY 0b101
static inline int largest(int a, int b) { return MAX(a, b); }
static inline int range(int n) { switch (n) { case 1 ... 5: return 1; default: return 0; } }
static inline int or_default(int n) { return n ?: 7; }
static inline void *step(void *p) { return p + 1; }
static inline int label_address(void) { void *l = &&here; goto *l; here: return 3; }
int old_style();
static inline int dollar$name(void) { return 1; }
static inline int (*returns_function(void))(int, int) { return largest; }
static inline void *as_object(int (*f)(int, int)) { return (void *)f; }
static inline int zero_init(void) { int xs[3] = { [0 ... 2] = 4 }; return xs[1]; }
extern int with_attribute(int *p) __attribute__((nonnull, pure));
_Noreturn void never(void);
