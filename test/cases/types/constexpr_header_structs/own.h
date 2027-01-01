struct opaque;
struct node { int value; struct node *next; };
struct with_volatile { volatile int v; int n; };
struct packed_wide { char tag; int value; } __attribute__((packed));
