#pragma once
enum shade { dark, mid, light, white };
enum sign { minus = -1, zero, plus };
enum wide : unsigned long { small_one = 1, huge = 1UL << 39 };
struct packed_bits {
    unsigned char lead : 3;
    unsigned : 5;
    enum shade shade : 2;
    unsigned long : 0;
    unsigned long forty : 40;
    enum sign sign : 2;
    enum shade last : 3;
};
union either_bits { enum shade shade : 2; unsigned long forty : 40; };
