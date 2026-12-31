#include <stdarg.h>
#include <stdio.h>

typedef int (*Writer)(char* restrict to, size_t size, const char* restrict format, va_list values);
struct logger { Writer write; va_list* pending; };

static inline int log_to(struct logger logger, char* to, size_t size, const char* format, ...) {
    va_list values;
    va_start(values, format);
    int n = logger.write(to, size, format, values);
    va_end(values);
    return n;
}
