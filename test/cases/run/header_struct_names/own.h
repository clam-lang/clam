struct point { int x; };
typedef struct { int y; int z; } struct_point;
static struct point one(void) { return (struct point){ 1 }; }
static struct_point two(void) { return (struct_point){ 2, 3 }; }
