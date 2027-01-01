(** Finds the functions whose call the headers warn of or forbid, with the two
    attributes that GCC has for that.

    {v
    // old.h
    __attribute__((warning("careful"))) int f(int n);
    __attribute__((error("too wide"))) int g(int n);
    v}

    Here [find "f"] is [Warning "careful"], and [find "g"] is
    [Error "too wide"].

    GCC reports such a call only if it is still there once the code is
    optimized, and clang only when it makes the machine code. Both are too late
    for us, so the compiler has to know of the marks itself. *)

type mark = Warning of string | Error of string

type t
(** The marks of all functions of the headers of one import. *)

val create : 'unit Clang.cursor list -> t
(** [create declarations] is for the headers with the [declarations] at their
    top level. *)

val find : string -> t -> mark option
(** [find name t] is the mark of the function [name], on any of its
    declarations. *)
