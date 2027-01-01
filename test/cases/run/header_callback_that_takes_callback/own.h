#pragma once
/* Pointers to functions whose last parameter is itself a pointer to a function: no attribute anywhere. */
typedef void (*handler)(int);
typedef void (*installer)(int signal, void (*handle)(int));
typedef int (*sorter)(void *base, int (*compare)(const void *, const void *));

struct table {
    void (*install)(void (*handle)(int));
    int (*each)(int count, int (*visit)(int));
};

static inline void install_with(installer install, handler handle) { install(2, handle); }
static inline int sort_with(sorter sort, int (*compare)(const void *, const void *)) { return sort(0, compare); }
static inline int run(struct table *t, int (*visit)(int)) { return t->each(3, visit); }
static inline void take(void (*install)(void (*)(void))) { install(0); }
