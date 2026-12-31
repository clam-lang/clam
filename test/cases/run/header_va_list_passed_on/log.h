#pragma once
#include <stdarg.h>
#include <stdio.h>
struct call { const char *format; va_list arguments; };
typedef int (*printer)(const char *, va_list);
static inline int log_all(const char *format, va_list arguments) { return vprintf(format, arguments); }
static inline int log_at(const char *format, va_list *arguments) { return vprintf(format, *arguments); }
static inline int log_call(struct call *call) { return vprintf(call->format, call->arguments); }
static inline int log_with(printer print, const char *format, ...) {
    va_list arguments;
    va_start(arguments, format);
    int written = print(format, arguments);
    va_end(arguments);
    return written;
}
static inline int log_kept(int (*print)(struct call *), const char *format, ...) {
    struct call call;
    call.format = format;
    va_start(call.arguments, format);
    int written = print(&call);
    va_end(call.arguments);
    return written;
}
static inline int log_pointer(int (*print)(const char *, va_list *), const char *format, ...) {
    va_list arguments;
    va_start(arguments, format);
    int written = print(format, &arguments);
    va_end(arguments);
    return written;
}
