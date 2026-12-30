#include <stdint.h>

struct inner {
    int* p;
};

struct outer {
    struct inner in;
};

struct partly_const {
    const int a;
    int b;
};

// These can change, or lead to one that can.
static int counter = 5;
static int tentative;
static int declared_extern;
extern int declared_extern;
static volatile int vol;
static _Thread_local int per_thread;
static int (*handler)(int);
static struct partly_const partly = {1, 2};
static const struct outer holds = {{&counter}};
static const struct inner* const far = &holds.in;
static int* const table[2] = {&counter, 0};
static const uintptr_t address = (uintptr_t)&counter;
static const struct inner unnamed = {(int[]){7}};

#define FAR (*far->p)
#define LENGTH ((int)sizeof(char[counter]))
