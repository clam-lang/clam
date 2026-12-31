(** Finds what a header declares with `_Float32`, `_Float64x` and the like.
    glibc has such functions for a program that is compiled with
    `-D__STDC_WANT_IEC_60559_TYPES_EXT__`:

    {v _Float32 modff32(_Float32 x, _Float32* whole); v}

    For clang, which reads the headers, glibc makes `_Float32` a typedef of
    `float`, and that is what Clam takes it for. For GCC it is a type of its own
    with the same values. So the two differ where C compares types, and not
    where it converts a value:

    {v
    modff32(2.75f, ...)       the `float` is converted
    modff32(..., &whole)      a `float*` is no `_Float32*`, so it needs a cast
    auto f = modff32;         no type that we can write is right for both
    v} *)

val name_in : 'unit Clang.ty -> string option
(** [name_in ty] is the first such type that [ty] is made of: `_Float32` for
    `_Float32*[2]`, and for a typedef of it. It does not look into a struct. *)

val of_function :
  'unit Clang.ty -> (C_include.extended_float option, string) result
(** [of_function ty] is what the C that uses a function of the type [ty] has to
    know, or [None] if there is no such type in [ty]. It is an error, with the
    name of the type, if the C can't use the function at all: the result is a
    `_Float32*`, or a parameter is a function that takes one. A cast of a
    function would have it called with another type than it has. *)
