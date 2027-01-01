#pragma once

// a struct with no tag: C can write it only through this header
typedef struct { int n; short parts[3]; } Rec;
enum mode { SLOW, FAST = 7 };
static inline int rec_sum(const Rec *rec) { return rec->n + rec->parts[0] + rec->parts[2]; }
