struct point { int x, y; char tag; };
struct __attribute__((packed)) header { char kind; int length; int values[4]; struct point at; double d; };
struct __attribute__((packed)) small { char kind; char name[4]; _Bool on; };
struct outer { struct header inner; };
struct __attribute__((packed, aligned(4))) both { char c; int i; };
