#include <stdint.h>

struct wide {
    uint64_t a : 40;
    int64_t b : 40;
    unsigned long long c : 33;
};

static inline struct wide *shared(void) {
    static struct wide wide;
    return &wide;
}
