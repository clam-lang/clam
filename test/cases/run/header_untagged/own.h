#define PAIR(a, b) struct { int a; } a##_s; struct { long b; double z; } b##_s;
#define INNER(a) struct { struct { int a; } in; } a##_o;
#define BOTH(a, b) INNER(a) INNER(b)
#define TYPES(a, b) typedef struct { char a; } a##_t; typedef struct { long b; } b##_t;
struct macros { PAIR(one, two) BOTH(three, four) };
TYPES(five, six)
