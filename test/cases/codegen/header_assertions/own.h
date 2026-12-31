#pragma once

enum color { RED, GREEN };
struct flags { unsigned int ready : 1; int count; };
extern int level;
static inline int next(int n) { return n + 1; }
#define TOTAL (level + 1)
