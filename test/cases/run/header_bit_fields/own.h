#include <stdint.h>
enum color { RED, GREEN, BLUE, WHITE };
struct flags {
    unsigned ready : 1;
    int level : 4;
    enum color color : 2;
    unsigned : 3;
    uint8_t small : 5;
    int : 0;
    _Bool on : 1;
    uint64_t wide : 40;
    char last;
};
typedef struct { uint32_t name; uint32_t pad; unsigned int pad2 : 16; unsigned int disposition : 8; unsigned int type : 8; } port;
union reg { struct { unsigned a : 4; unsigned b : 28; }; unsigned all; };
