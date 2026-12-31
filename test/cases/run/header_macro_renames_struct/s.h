#pragma once
struct item { int a; int cells[2]; };
struct item64 { long a; long cells[2]; };
typedef struct { int w; } Size;
typedef struct { long w; } Size64;
/* As glibc did with `#define stat stat64`: C text after this that says `struct item` means `struct item64`. */
#define item item64
#define Size Size64
static inline long item_a(struct item *p) { return p->a; }
