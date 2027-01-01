#pragma once

enum color { RED, GREEN = 5, BLUE };
enum small : unsigned char { TINY = 200 };
#define LIMIT 4
#define WIDE (LIMIT * 2)
struct pix { enum color c; enum small s; int xs[LIMIT]; };
typedef struct { struct { short w; } sizes[LIMIT]; enum { OFF, ON } state; } Panel;
static inline int sum(const struct pix *p) {
    int t = (int)p->c + (int)p->s;
    for (int i = 0; i < LIMIT; i++) t += p->xs[i];
    return t;
}
