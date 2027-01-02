#pragma once

int length(const char *text) __attribute__((nonnull));
int apply(int (*f)(int), int n) __attribute__((nonnull(1)));
int plain(const char *text);
char *given(void);
#define NOTHING ((char *)0)
#define renamed length
