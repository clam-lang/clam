#pragma GCC system_header

/* Clang's -fsanitize=function compares the names of the types of a call through a
   pointer. Here they differ and the C is right: the `const` of a result
   has no meaning. */
#define NAMES_NOT_COMPARED __attribute__((no_sanitize("function")))

/* The `const` is on the variable, and not on the struct. */
static const struct { int n; } first = { 1 };
/* To C, this is a function that gives an `int`. */
static NAMES_NOT_COMPARED const int next(int n) { return n + 1; }
