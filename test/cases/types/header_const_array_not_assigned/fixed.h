#pragma once
/* fixed.h: with -DPLAIN the members are not `const`, and the program must print the same */
#ifdef PLAIN
#define CONST
#else
#define CONST const
#endif
struct fixed { CONST int id; int uses; };
struct table { CONST int ids[2]; struct fixed rows[2]; };
struct deep { struct { CONST int inner; } in; int after; };
static inline struct fixed fixed_of(int id) { return (struct fixed){ id, id + 1 }; }
static inline int fixed_sum(struct fixed f) { return f.id * 10 + f.uses; }
static inline int table_sum(const struct table *t) { return t->ids[0] + 3 * t->ids[1] + 5 * t->rows[0].id + 7 * t->rows[1].uses; }
