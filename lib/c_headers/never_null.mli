(** Finds the parameters and results that a C header says are never null, in
    another way than the `_Nonnull` of clang, which is a part of the type
    ([Clang.is_non_null]). *)

type t = {
  parameters : bool list;  (** whether each parameter is never null *)
  result : bool;  (** whether the result is never null *)
}

val of_function : 'unit Clang.cursor -> t
(** [of_function function_] is what the declaration [function_] says so of. Only
    a pointer can be marked. These are the ways to say it, and what is never
    null by each:

    {v
    __attribute__((nonnull)) int f(int *a, int *b);               `a` and `b`
    __attribute__((nonnull(1, 3))) int g(int *a, int *b, int *c); `a` and `c`
    int h(int *a __attribute__((nonnull)), int *b);               `a`
    int i(int a[static 2], int *b);                               `a`
    __attribute__((returns_nonnull)) int *j(int *a);              the result
    v}

    Other spellings, as `[[gnu::nonnull]]` and the `__nonnull((1, 3))` of glibc,
    are the same to clang. In a declaration after one that has the attribute,
    clang does not show it. An argument for a `...` has no parameter, so a
    number for one says nothing here. *)
