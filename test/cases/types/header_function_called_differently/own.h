#pragma once

/* A function that keeps other registers than the C compiler takes for granted. */
#define OTHER __attribute__((preserve_most))

OTHER int next(int n);
typedef int (*callback)(int) OTHER;
int call(callback f);
struct handlers { callback f; int count; };
#define NEXT next
