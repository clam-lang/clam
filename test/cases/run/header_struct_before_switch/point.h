#pragma once

typedef struct point {
    int x;
} point;

static inline int get(point p) { return p.x; }
