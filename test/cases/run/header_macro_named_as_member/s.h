#pragma once
struct s { int cells; int other; };
/* After this line, C text that says `cells` means `other`. */
#define cells other
static inline int first(const struct s *p) { return (p->cells); }
