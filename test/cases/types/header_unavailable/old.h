#pragma once

__attribute__((unavailable("use `next`"))) int before(int n);
__attribute__((unavailable)) static inline int silent(int n) { return n; }
__attribute__((error("the \"size\" is wrong"))) int wrong_size(int n);
[[gnu::error("too wide")]] int wide(int n);
int late(int n);
int late(int n) __attribute__((unavailable("found later")));
int fine(int n);
extern __attribute__((unavailable("no longer set"))) int count;
typedef int old_int __attribute__((unavailable("use `int`")));
struct __attribute__((unavailable("use `pair`"))) old_pair { int a; };
struct half { int a; __attribute__((unavailable("always 0"))) int b; };
enum color { RED, GREEN __attribute__((unavailable("use `RED`"))) };
#define ALIAS before
#define NEXT_RED (RED + 1)
#define GREEN_TWICE (GREEN * 2)
#define AREA (wide(2) * 3)
#define NARROW ((old_int)1)
#define AGAIN ALIAS
