#pragma once

__attribute__((nonnull)) static inline int all(const char *format, ...) { return format[0]; }
__attribute__((nonnull(1, 2))) static inline int second(const char *format, ...) { return format[0]; }
static inline int unmarked(const char *format, ...) { return format == 0; }

typedef int (*callback)(int *a) __attribute__((nonnull));
static inline int called(int *a) { return a == 0; }
