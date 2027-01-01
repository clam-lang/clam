(** Which storage class specifiers a declaration can have together. [Modules]
    asks for what is declared outside of functions, and [Resolve] for the
    variables of a function.

    As in C23 (6.7.2), a declaration has one, and has none twice. These pairs
    are the exceptions, in either order:

    {v
                    static   extern   constexpr   register   thread_local
    auto            yes      yes      yes         yes        yes
    thread_local    yes      yes      no          no
    constexpr       yes      no                   yes
    v}

    `inline` and `_Noreturn` are not storage classes, and C23 lets them repeat.
*)

(** What the declaration declares. `constexpr` is a storage class of a variable
    only. On a function it is as in C++, where it goes with any of the others.
*)
type declares = Variable | Function

val first_error :
  Token.t list -> declares:declares -> Source.Diagnostic.t option
(** [first_error specifiers ~declares] is the error for the first of
    [specifiers] that cannot be with one before it, or [None] if they can all be
    together. [specifiers] can also have others than storage classes.

    {v
    static static int a = 1;       error: duplicate `static` specifier
    extern constexpr int N = 4;    error: cannot combine `constexpr` with `extern`
    static constexpr int M = 4;    None
    v} *)
