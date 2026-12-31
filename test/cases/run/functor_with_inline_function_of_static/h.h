static int counter = 5;
static inline int bump(void) { return ++counter; }
static inline int* where(void) { return &counter; }
