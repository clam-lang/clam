#include <stdint.h>

/* An attribute moves a member of each, or adds to the end. */
struct shifted { char c; struct { int i; }; } __attribute__((packed, aligned(4)));
struct aligned { char c; struct { char i; } __attribute__((aligned(4))); };
struct aligned_bits { int a : 3; int b : 3 __attribute__((aligned(4))); };
struct __attribute__((packed, aligned(4))) both { char c; int i; };
struct vector { double x; double y; } __attribute__((aligned(32)));
struct big { char c; struct vector v; };

static inline struct vector scaled(struct vector v, double by) {
    return (struct vector){ v.x * by, v.y * by };
}
static inline int is_aligned(const struct vector* v) {
    return (uintptr_t)v % 32 == 0;
}
