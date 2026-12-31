#include <stdint.h>

/* Arrays, which C cannot assign. */
struct grid { int cells[2][3]; char name[8]; };
static inline int grid_sum(struct grid g) {
    int sum = 0;
    for (int i = 0; i < 2; i++)
        for (int j = 0; j < 3; j++) sum += g.cells[i][j];
    return sum + g.name[0];
}
static inline struct grid grid_of(int n) {
    return (struct grid){ { { n, n }, { n } }, "abc" };
}

/* A member that C cannot assign, and one with such a struct in it. */
struct fixed { const int id; int uses; };
struct holder { struct fixed first; int after; };
static inline int fixed_sum(struct fixed f) { return f.id * 10 + f.uses; }
static inline struct fixed fixed_of(int id) { return (struct fixed){ id, 1 }; }

struct table { const int ids[2]; struct fixed rows[2]; };
static inline int table_sum(struct table t) {
    return t.ids[0] + 10 * t.ids[1] + 100 * t.rows[0].id + 1000 * t.rows[1].uses;
}

/* The name of a member is a macro, as in glibc's `struct sigaction`. */
struct action {
    union { int handler_; long other_; } u_;
    int plain;
};
#define handler u_.handler_
#define plain plain

/* A member that is called, and a macro with parameters of its name. */
struct callbacks { int (*apply)(int); };
#define apply(x) not_this_one(x)

/* Structs without a name. */
struct shape {
    struct { int x, y; } corner;
    struct { short w; } sizes[2];
};
typedef struct { int value; } *Handle;
typedef struct { long a; } Size;
static inline Handle handle_of(int value) {
    static __typeof__(*(Handle)0) one;
    one.value = value;
    return &one;
}

/* Members of members that have no name either. */
struct variant {
    int tag;
    union { int i; struct { short lo, hi; }; float f; };
    int last;
};
static inline int variant_sum(struct variant v) { return v.tag + v.i + v.last; }

/* Bit-fields, with some that are only padding. */
struct bits { unsigned a : 3; int : 5; signed b : 4; int : 0; unsigned char c : 1; };

struct __attribute__((packed)) packed { char a; int b; uint16_t c; };

union number { int i; float f; int both[2]; };

struct ticking { volatile int now; struct ticking* next; };
