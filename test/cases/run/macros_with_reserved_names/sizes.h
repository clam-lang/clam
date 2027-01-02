#pragma once

#define _WIDTH 3
#define _DEPTH (_WIDTH + 4)
#define _HEIGHT 5
#define _UNUSED 9

/* A macro hides a function of the same name. */
static inline int _area(void) { return 1; }
#define _area 15
