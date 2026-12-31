#pragma once
struct s { int size; int other; };
static struct s shared = { 1, 2 };
/* C text after this line that says `size` means `other`. */
#define size other
/* So this is `shared.other`, which is 2. */
#define SHARED_SIZE (shared.size)
#define TWICE_SIZE (shared.size * 2)
