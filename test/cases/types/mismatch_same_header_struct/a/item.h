#include "inner.h"
typedef struct { int value; } Item;
typedef union { int whole; char part; } Either;
typedef enum { LOW, HIGH } Level;
typedef int Number;
struct tagged { int value; };
enum mood { SAD };
struct outer_a { struct { int value; } inside; };
