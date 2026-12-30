/* Nothing here keeps this from being included twice. */
typedef struct { int value; } Item;
static int counter = 5;
static inline int bump(void) { return ++counter; }
#define NEXT (counter + 1)
