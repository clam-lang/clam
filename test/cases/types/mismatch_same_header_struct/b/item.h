#include "inner.h"
typedef struct { int value; } Item;
typedef union { int whole; char part; } Either;
typedef enum { NEAR, FAR } Level;
typedef long Number;
struct tagged { int value; };
enum mood { GLAD };
struct outer_b { struct { int value; } inside; };
