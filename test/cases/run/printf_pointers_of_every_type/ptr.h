#pragma once

struct opaque;
struct known { int x; };
typedef struct known *known_ptr;
typedef void (*handler)(int);
static inline struct opaque *hidden(void) { return (struct opaque *)8; }
static inline handler no_handler(void) { return 0; }
extern int counter_storage;
