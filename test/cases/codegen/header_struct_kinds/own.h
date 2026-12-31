struct grid { int cells[2]; };
struct fixed { const int id; };
struct shape { struct { int x; } corner; union { int side; float area; }; };
struct action { int handler_; };
#define handler_ handler_

struct opaque;
struct opaque* opaque(void);
