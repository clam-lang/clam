#pragma once
#include <stdarg.h>
#include <stdio.h>
static inline int log_all(const char *format, va_list arguments) { return vprintf(format, arguments); }
static inline int log_with(int (*print)(const char *, va_list), const char *format, ...) {
    va_list arguments;
    va_start(arguments, format);
    int written = print(format, arguments);
    va_end(arguments);
    return written;
}
