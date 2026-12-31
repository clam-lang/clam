#pragma once
#include <stdint.h>
#include <stddef.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>
/* Functions that are declared in the ways that real headers use. */
__attribute__((noreturn)) void stop_old(int code);
[[noreturn]] void stop_new(int code);
_Noreturn void stop_c11(int code);
__attribute__((const)) int pure_one(int n);
__attribute__((pure, nonnull(1), warn_unused_result)) int counted(const char *text);
__attribute__((format(printf, 1, 2))) int shown(const char *format, ...);
__attribute__((malloc, alloc_size(1))) void *made(size_t size);
__attribute__((weak)) int maybe(int n);
__attribute__((visibility("default"))) int seen(int n);
__attribute__((always_inline)) static inline int always(int n) { return n + 1; }
__attribute__((gnu_inline)) extern inline int gnu(int n) { return n + 2; }
static inline int plain_inline(int n) { return n + 3; }
inline int c99_inline(int n) { return n + 4; }
static int plain_static(int n) { return n + 5; }
__attribute__((noinline, cold)) static int cold(int n) { return n + 6; }
__attribute__((deprecated("use seen"))) int old(int n);
int no_prototype();
int with_void(void);
const int const_result(int n);
volatile int volatile_result(int n);
const char *const const_pointer_result(int n);
int with_const(const int n, char *const p, const char *restrict q);
int with_array(int cells[3], int grid[][2], const char name[static 4]);
int with_function(int visit(int), void (*done)(void));
int with_register(register int n);
enum small { S0, S1 };
enum negative { N0 = -1, N1 };
enum fixed : uint8_t { F0, F1 };
enum wide : long { W0 = 5000000000L };
enum __attribute__((packed)) tight { T0, T1 };
enum small with_enum(enum small s, enum negative n, enum fixed f, enum wide w, enum tight t);
enum fixed *with_enum_pointer(enum fixed *f, enum small (*visit)(enum negative));
_Float32 float32_result(_Float64 x);
_Float64x wider(_Float32x x);
long double ld(long double x);
double _Complex complex_result(float _Complex z);
__int128 wide_result(unsigned __int128 n);
_Bool bool_result(_Bool b);
typedef int (*callback)(int);
callback callback_result(callback c);
int (*returns_function(int n))(int);
int (*returns_array(void))[3];
int with_struct(struct { int a; } *anonymous);
struct pair { int a, b; };
struct pair pair_result(struct pair p, const struct pair *q);
int variadic(int n, ...);
int long_name(int a, int b, int c, int d, int e, int f, int g, int h, double i, double j, char k, short l);
extern int renamed(int n) __asm__("renamed_symbol");
#define as_macro(n) ((n) + 7)
int both(int n);
#define both(n) ((n) + 8)
int alias_target(int n);
#define alias alias_target

/* Only one C file includes this, so the definitions can be here. */
#include <stdio.h>
#include <stdarg.h>
#undef both
void stop_old(int code) { exit(code); }
void stop_new(int code) { exit(code); }
void stop_c11(int code) { exit(code); }
int pure_one(int n) { return n; }
int counted(const char *text) { return (int)strlen(text); }
int shown(const char *format, ...) { (void)format; return 1; }
void *made(size_t size) { return malloc(size); }
int maybe(int n) { return n; }
int seen(int n) { return n; }
extern inline int c99_inline(int n);
int gnu(int n) { return n + 2; }
int old(int n) { return n; }
int no_prototype() { return 1; }
int with_void(void) { return 1; }
const int const_result(int n) { return n; }
volatile int volatile_result(int n) { return n; }
const char *const const_pointer_result(int n) { (void)n; return "x"; }
int with_const(const int n, char *const p, const char *restrict q) { (void)p; (void)q; return n; }
int with_array(int cells[3], int grid[][2], const char name[static 4]) { return cells[0] + grid[0][0] + name[0]; }
int with_function(int visit(int), void (*done)(void)) { (void)done; return visit(1); }
int with_register(register int n) { return n; }
enum small with_enum(enum small s, enum negative n, enum fixed f, enum wide w, enum tight t) { (void)n; (void)f; (void)w; (void)t; return s; }
enum fixed *with_enum_pointer(enum fixed *f, enum small (*visit)(enum negative)) { (void)visit; return f; }
_Float32 float32_result(_Float64 x) { return (_Float32)x; }
_Float64x wider(_Float32x x) { return x; }
long double ld(long double x) { return x; }
double _Complex complex_result(float _Complex z) { return z; }
__int128 wide_result(unsigned __int128 n) { return (__int128)n; }
_Bool bool_result(_Bool b) { return b; }
callback callback_result(callback c) { return c; }
static int id(int n) { return n; }
int (*returns_function(int n))(int) { (void)n; return id; }
static int three[3];
int (*returns_array(void))[3] { return &three; }
struct pair pair_result(struct pair p, const struct pair *q) { (void)q; return p; }
int variadic(int n, ...) { return n; }
int long_name(int a, int b, int c, int d, int e, int f, int g, int h, double i, double j, char k, short l) { return a + b + c + d + e + f + g + h + (int)i + (int)j + k + l; }
int renamed(int n) { return n; }
#undef both
int both(int n) { return n; }
int alias_target(int n) { return n; }
#define both(n) ((n) + 8)
