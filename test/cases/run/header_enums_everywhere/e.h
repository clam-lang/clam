#pragma once
#include <stdint.h>

/* Clang's -fsanitize=function compares the names of the types of a call through a
   pointer. Here they differ and the C is right: our function takes the integer
   type of the enum. */
#define NAMES_NOT_COMPARED __attribute__((no_sanitize("function")))
enum small { S0, S1 };
enum negative { N0 = -1, N1 };
enum fixed : uint8_t { F0, F1 = 200 };
enum fixed_signed : short { G0 = -3, G1 };
enum wide : long { W0 = 5000000000L };
enum big { B0 = 0x80000000u };
enum huge { H0 = 0x100000000 };
enum __attribute__((packed)) tight { T0, T1 };
enum __attribute__((packed)) tight_wide { U0, U1 = 1000 };
typedef enum { A0, A1 } no_tag;
enum forward_fixed : int;
enum forward_fixed : int { X0 = 7 };
struct all { enum small s; enum negative n; enum fixed f; enum fixed_signed g; enum wide w; enum big b; enum huge h; enum tight t; enum tight_wide u; no_tag a; enum small bit : 2; enum fixed fbit : 3; };
static inline long all_sum(const struct all *p) { return (long)p->s + p->n + p->f + p->g + (long)(p->w / 1000000000) + (long)(p->b >> 28) + (long)(p->h >> 30) + p->t + p->u + p->a + p->bit + p->fbit; }
static inline NAMES_NOT_COMPARED enum fixed next_fixed(enum fixed f) { return (enum fixed)(f + 1); }
static inline void set_all(enum small *s, enum fixed *f, enum wide *w, enum tight *t, no_tag *a) { *s = S1; *f = F1; *w = W0; *t = T1; *a = A1; }
static inline NAMES_NOT_COMPARED int each(enum negative (*visit)(enum tight, enum fixed_signed)) { return (int)visit(T1, G1); }
static enum huge kept_huge = H0;
#define FIRST S1
#define LARGE H0
