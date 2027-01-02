#pragma once

struct plain {
    int *both[2];
};

struct __attribute__((packed)) held {
    char kind;
    struct plain *_Nonnull at;
    int *both[2];
};
