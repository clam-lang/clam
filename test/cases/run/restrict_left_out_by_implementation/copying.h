#include <stddef.h>
#include <string.h>

static inline void *copy_bytes(void *dst, const void *src, size_t n) { return memcpy(dst, src, n); }
