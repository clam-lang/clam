struct desc { unsigned long addr; unsigned int len; unsigned int flags; };
typedef struct desc desc_t __attribute__((aligned(16)));
typedef struct desc packed_desc __attribute__((aligned(1)));
typedef unsigned int packed_uint __attribute__((aligned(1)));
struct ring { unsigned int count; desc_t *first; };
struct tight { char c; packed_uint n; packed_uint more[2]; };
typedef int packed_ints[4] __attribute__((aligned(1)));
static inline unsigned int length(const packed_uint *at) { return *at; }
static inline unsigned long low_bits(const desc_t *at) { return (unsigned long)at % 16; }
static inline desc_t *same(desc_t *at) { return at; }
static desc_t shared = { 1, 2, 3 };
typedef int wide __attribute__((aligned(16)));
typedef struct { long at; long next; } Block __attribute__((aligned(16)));
typedef struct desc d24 __attribute__((aligned(32)));
struct has_wide { char c; wide w; };
#define FIRST (*(packed_uint *)((char *)&shared + 1))
#define SHARED shared
typedef void (*visit_t)(desc_t *at, desc_t by_value, int n);
static inline void each(visit_t visit) { visit(&shared, shared, 3); }
static inline int is(const void *p, unsigned long n) { return (unsigned long)p % n == 0; }
extern desc_t outer;
extern packed_uint outer_odd[3];
struct pack_bytes { char c; packed_desc inside; } ;
static struct pack_bytes odd_struct = { 'x', { 10, 20, 30 } };
typedef union { long a; char b[16]; } either __attribute__((aligned(8)));
typedef struct { int a; union { int x; packed_uint y; }; struct { char t; packed_uint z; }; } mix;
typedef mix mix1 __attribute__((aligned(1)));
typedef char *name_t __attribute__((aligned(16)));
typedef desc_t row_t[2];
