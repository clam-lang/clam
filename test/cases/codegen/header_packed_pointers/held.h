#pragma once

struct member_packed {
    char kind;
    int *both[2] __attribute__((packed));
};

#pragma pack(push, 1)
struct pragma_packed {
    char kind;
    int *both[2];
};
#pragma pack(pop)

struct plain_inner {
    int *both[2];
};

struct __attribute__((packed)) outer_packed {
    char kind;
    struct plain_inner inner;
    struct plain_inner many[2];
};

struct __attribute__((packed)) inner_packed {
    char kind;
    int *both[2];
};

struct outer_plain {
    char kind;
    struct inner_packed inner;
    struct inner_packed *at;
};

static inline int first(int *both[2]) { return *both[0]; }
