// These two functions are found before those of libclang with the same names. So
// every call that the compiler makes comes here, and is passed on.

#define _GNU_SOURCE
#include <clang-c/Index.h>
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>

#include <caml/mlvalues.h>

static int parsed = 0;
static int freed = 0;

static void* of_libclang(const char* name) {
    void* function = dlsym(RTLD_NEXT, name);
    if (!function) {
        fprintf(stderr, "libclang has no %s\n", name);
        abort();
    }
    return function;
}

typedef CXTranslationUnit Parse(
    CXIndex, const char*, const char* const*, int, struct CXUnsavedFile*, unsigned, unsigned
);
typedef void Dispose(CXTranslationUnit);

CXTranslationUnit clang_parseTranslationUnit(
    CXIndex index,
    const char* path,
    const char* const* args,
    int arg_count,
    struct CXUnsavedFile* others,
    unsigned other_count,
    unsigned options
) {
    Parse* parse = (Parse*)of_libclang("clang_parseTranslationUnit");
    CXTranslationUnit unit = parse(index, path, args, arg_count, others, other_count, options);
    if (unit) parsed++;
    return unit;
}

void clang_disposeTranslationUnit(CXTranslationUnit unit) {
    Dispose* dispose = (Dispose*)of_libclang("clang_disposeTranslationUnit");
    freed++;
    dispose(unit);
}

value units_parsed(value unit) {
    (void)unit;
    return Val_int(parsed);
}

value units_freed(value unit) {
    (void)unit;
    return Val_int(freed);
}
