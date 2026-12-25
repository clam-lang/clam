#ifndef OWN_H
#define OWN_H
#include <stddef.h>
typedef struct Point {
    int x;
    long y;
    short rest[3];
    struct Point* next;
} Point;
enum color { RED, GREEN = 2, BLUE };
typedef unsigned int count;
#define LIMIT 10
#define SUM (LIMIT + BLUE)
#define NEGATIVE -7
#define BIG 0x7fffffffffffffffull
#define LETTER 'A'
#define TWICE(x) ((x) * 2)
#define KEYWORD static
#define EMPTY
size_t strlen(const char* s);
#endif
