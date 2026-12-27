static int next_b(void) { return 10; }
#undef CONSTANT
#define B_VALUE (next_b() + 1)
#define CONSTANT 6
