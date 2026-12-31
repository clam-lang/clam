typedef struct { int kind; union { int side; float radius; }; int cells[2]; } Shape;
typedef struct { const int id; int uses; } Fixed;
static inline int total(Shape s) { return s.kind + s.side + s.cells[0] + s.cells[1]; }
static inline int fixed_total(Fixed f) { return f.id + f.uses; }
