struct event {
    char kind;
    union { int key; double at; struct { short low; short high; }; };
    char last;
};
typedef union { struct { char a; long b; }; struct { long c; char d; }; } overlay;
#define TWICE(a, b) struct { char a; }; struct { long b; };
struct macro { TWICE(first, second) };
