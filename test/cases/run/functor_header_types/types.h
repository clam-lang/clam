typedef struct { int x; int y; } Point;
typedef union { int whole; float real; } Number;
typedef enum { RED = 3, GREEN = 8 } Color;
typedef struct __attribute__((packed)) { char letter; int n; } Packed;
typedef int Row[3];
