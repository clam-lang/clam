#pragma pack(push, 1)
struct packed { char tag; int value; short tail; };
#pragma pack(pop)
struct __attribute__((packed)) packed_bits { unsigned a : 3; unsigned b : 13; int c; };
struct bits { unsigned low : 4; signed int mid : 5; unsigned : 3; unsigned : 0; unsigned char high : 2; _Bool on : 1; };
struct aligned { _Alignas(32) int x; char y; };
typedef struct __attribute__((aligned(64))) { int z; } wide_t;
struct anon { int kind; union { int whole; float real; struct { short lo; short hi; }; }; struct { int p, q; }; };
union word { unsigned all; unsigned char bytes[4]; struct { unsigned lo : 16; unsigned hi : 16; } half; };
struct node { int value; struct node *next; };
struct nested { struct packed inner[2]; union word w; enum { RED = 1, GREEN } colour; };
struct opaque;
struct holder { struct opaque *o; int n; };
struct with_const { const int id; int n; };
