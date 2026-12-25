#include <stddef.h>
struct point { int x; int y; };
int point(struct point p) ;
typedef struct point Spot;
struct tree {
    struct node { int value; struct node *next; } first;
    enum kind { LEAF = 4, BRANCH } kind_of;
    union any { int i; float f; } any;
    struct hidden *hidden;
};
struct forward;
struct holder { struct forward *f; };
union number { int i; float f; };
