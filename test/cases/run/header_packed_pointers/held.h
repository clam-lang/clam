#pragma once

struct __attribute__((packed)) held {
    char kind;
    int *both[2];
};
