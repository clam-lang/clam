#pragma once
#include <stdint.h>

enum color { RED, GREEN };
enum small : uint8_t { TINY = 1 };
struct pixel { enum small size; int at; };

static inline enum color next(enum color c) { return c == RED ? GREEN : RED; }
