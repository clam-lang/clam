#pragma once

#include <stddef.h>

typedef struct { int x; } point;
typedef enum { RED, BLUE } color;

static int counter = 5;
static const int limit = 9;
static const int size = sizeof(counter);
#define SIZE sizeof(counter)
#define TEN 10
static int next(void) { return ++counter; }
static inline int twice(int n) { return 2 * n; }
