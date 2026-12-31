#pragma once
#include <stdbool.h>
#include <stdint.h>

enum colour { RED, GREEN, BLUE };
enum big : unsigned long { SMALL = 1, HUGE = 0x100000000UL };

struct wide {
    unsigned long a : 40;
    long b : 40;
    unsigned long long c : 64;
    bool d : 1;
    enum colour e : 2;
    enum big f : 40;
    unsigned g : 32;
    uint8_t h : 3;
};

struct outer {
    struct wide inner;
    struct wide many[2];
    struct {
        unsigned long x : 50;
    };
};

union either {
    unsigned long u : 48;
    long s : 48;
};
