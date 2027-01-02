#pragma once

#include <stdint.h>

/* Clang's -fsanitize=function compares the names of the types of a call through a
   pointer. Here they differ and the C is right: our function takes the integer
   type of the enum. */
#define NAMES_NOT_COMPARED __attribute__((no_sanitize("function")))

enum plain { PLAIN_A, PLAIN_B };
enum negative { NEGATIVE = -1, POSITIVE };
enum small : uint8_t { SMALL_A, SMALL_B = 200 };
enum large { LARGE = 0x1ffffffffLL };
enum __attribute__((packed)) tight { TIGHT_A, TIGHT_B };

static inline NAMES_NOT_COMPARED int on_plain(int (*f)(enum plain), enum plain v) { return f(v); }
static inline NAMES_NOT_COMPARED int on_negative(int (*f)(enum negative), enum negative v) { return f(v); }
static inline NAMES_NOT_COMPARED int on_small(int (*f)(enum small), enum small v) { return f(v); }
static inline NAMES_NOT_COMPARED int on_large(int (*f)(enum large), enum large v) { return f(v); }
static inline NAMES_NOT_COMPARED int on_tight(int (*f)(enum tight), enum tight v) { return f(v); }

/* With no tag: C reaches the type through the typedef or the member. `small` is
   a macro too, and the C writes `enum small`. */
typedef enum { OFF, ON } State;
struct lamp { enum { RED, GREEN } color; enum { DIM, BRIGHT } level : 2; State state; };
static inline NAMES_NOT_COMPARED int is_on(const struct lamp* lamp, State (*state)(const struct lamp*)) { return state(lamp) == ON; }
#define small 3
