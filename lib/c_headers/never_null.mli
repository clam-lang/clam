(** Finds the parameters that a C header says are never null, in another way
    than the `_Nonnull` of clang, which is a part of the type
    ([Clang.is_non_null]). *)

val parameters : 'unit Clang.cursor -> bool list
(** [parameters function_] is whether the declaration [function_] says so of
    each of its parameters, if that is a pointer. These are the ways to say it,
    and what is never null by each:

    {v
    __attribute__((nonnull)) int f(int *a, int *b);               `a` and `b`
    __attribute__((nonnull(1, 3))) int g(int *a, int *b, int *c); `a` and `c`
    int h(int *a __attribute__((nonnull)), int *b);               `a`
    int i(int a[static 2], int *b);                               `a`
    v}

    Other spellings, as `[[gnu::nonnull]]` and the `__nonnull((1, 3))` of glibc,
    are the same to clang. In a declaration after one that has the attribute,
    clang does not show it. An argument for a `...` has no parameter, so a
    number for one says nothing here. *)
