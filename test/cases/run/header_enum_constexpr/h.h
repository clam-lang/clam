enum color { RED, GREEN = 5, BLUE };
enum small : unsigned char { TINY = 200 };
#define LIMIT 4
struct pix { enum color c; enum small s; int xs[LIMIT]; };
static inline int sum(struct pix p) { int t = p.c + p.s; for (int i = 0; i < LIMIT; i++) t += p.xs[i]; return t; }
