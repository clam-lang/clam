# c-testsuite

C6 translations of the `tests/single-exec` programs of c-testsuite (https://github.com/c-testsuite/c-testsuite) that come from scc (git://git.simple-cc.org/scc, ISC licence, see `LICENSE`). Each `NNNNN.c6` is test `NNNNN.c` and must parse with no diagnostics; `NNNNN.expected` is the original's expected output, kept for when there is a back end, and the case runner ignores it.

Translation rules: the whole type comes before the name (`int[2] arr`, `int* p`, `int()* f`); tags become `type N = struct { ... };`; `typedef` becomes `type`; `->` becomes `.`; a cast becomes `#as(T, x)`; `#include <h.h>` becomes `module h = #include "<h.h>";`; an object-like `#define` becomes `constexpr` and a function-like one a function; a C string is `c"..."`; a null pointer constant is `nullptr` and the pointer that holds it is `T*?`; `f(void)` becomes `f()`; file-level `static` is dropped; an array used as a pointer is written `&a[0]`. Names, order and layout follow the original.

These are parser tests. `#as` is written only where the C source has a cast: the implicit conversions C6 removes (between arithmetic types, from `void*`, `const char*` to `char*`) are left as they are, so some of these programs will be rejected by later phases until they are revisited.

Tests that are not translated, each with its reason, are listed in `SKIPPED.md`.
