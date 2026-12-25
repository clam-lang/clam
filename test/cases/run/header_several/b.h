static int next_b(void) { return 10; }
#undef PART
#undef VALUE
#undef CONSTANT
#define PART next_b()
#define VALUE (PART + 1)
#define CONSTANT 6
