#include <stdio.h>
#include <stdlib.h>

// Each way in which a header says that a function does not return.
[[noreturn]] static inline void by_attribute(int code) { exit(code); }
[[_Noreturn]] static inline void by_old_attribute(int code) { exit(code); }
static inline _Noreturn void by_keyword(int code) { exit(code); }
__attribute__((noreturn)) static inline void by_gnu(int code) { exit(code); }
[[gnu::noreturn]] static inline void by_gnu_prefix(int code) { exit(code); }

// Only the later declaration says so.
static inline void by_later(int code);
__attribute__((noreturn)) static inline void by_later(int code) { exit(code); }

static inline int strlen_of(const char* text) { int n = 0; while (text[n]) n++; return n; }
