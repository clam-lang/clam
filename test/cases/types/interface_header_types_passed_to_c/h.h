struct point { int x; int y; };
struct opaque;
union both { int i; float f; };
enum colour { RED, GREEN };
typedef struct point point_t;
typedef void (*visit_t)(struct point);
