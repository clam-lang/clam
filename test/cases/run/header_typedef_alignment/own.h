#include <stdint.h>

/* The typedef aligns more than the struct does. */
typedef struct { long at; long size; } Block __attribute__((aligned(16)));
static inline int is_aligned(const Block* block) { return (uintptr_t)block % 16 == 0; }
