typedef struct { unsigned a : 3; int b : 5; } Bits;
struct inner { int n; };
typedef struct { struct inner inner; } Outer;
typedef struct __attribute__((packed)) { char c; int n; } Packed;
static inline int sum(Packed p) { return p.c + p.n; }
