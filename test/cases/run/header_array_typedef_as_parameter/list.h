#pragma once
/* The shape of `va_list` on x86-64: an array of one struct, so a parameter of this type is a pointer. */
typedef struct list_tag { int next; int *values; } list[1];
static inline int list_take(list l) { return l->values[l->next++]; }
typedef int (*taker)(list);
static inline int list_with(taker take, int *values) {
    list l;
    l->next = 0;
    l->values = values;
    int first = take(l);
    return first * 10 + list_take(l);
}
