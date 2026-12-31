/* 24 bytes that start at a multiple of 16: C has no array of these. */
typedef struct { long numbers[3]; } Odd __attribute__((aligned(16)));
static inline long first(Odd* odd) { return odd->numbers[0]; }
static inline Odd make(void) { Odd odd = { { 1, 2, 3 } }; return odd; }
