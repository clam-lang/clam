#pragma once

#ifdef __clang__
#define NOT_NULL _Nonnull
#else
#define NOT_NULL
#endif

struct plain {
    int *both[2];
};

struct __attribute__((packed)) held {
    char kind;
    struct plain *NOT_NULL at;
    int *both[2];
};
