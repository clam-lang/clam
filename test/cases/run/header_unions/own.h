#include <stddef.h>
union number { int i; float f; };
typedef union { long l; void *p; } word;
struct event {
    int kind;
    union { int key; double at; } data;
    union number numbers[2];
};
union nested { struct { char a; long b; } both; union number n; };
union list { union list *next; int last; };
typedef union number (*convert)(union number);
