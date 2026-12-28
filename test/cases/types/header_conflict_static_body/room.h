#ifndef SIZE
#define SIZE 4
#endif
enum { ROOMS = SIZE };
static int area = SIZE;
static int room(void) { return SIZE; }
static inline int by_function(void) { return room(); }
static int by_enumerator(void) { return ROOMS; }
static int by_variable(void) { return area; }
struct box { char bytes[SIZE]; };
static int by_struct(void) { return sizeof(struct box); }
typedef struct { struct { char bytes[SIZE]; } inside; } Crate;
static int by_unnamed_struct(void) { return sizeof(Crate); }
typedef char Row[SIZE];
static int by_typedef(void) { return sizeof(Row); }
#define BY_MACRO (room() + 1)
static int same(void) { return 2; }
