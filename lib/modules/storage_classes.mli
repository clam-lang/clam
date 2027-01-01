(** Which storage class specifiers a declaration can have together. [Modules]
    reports what is wrong outside of functions, and [Resolve] in them.
    [Interface] and [Check] only ask, so as not to report more about such a
    declaration.

    As in C23 (6.7.2), a declaration has one, and has none twice. These pairs
    are the exceptions, in either order:

    {v
                    static   extern   constexpr   register   thread_local
    auto            yes      yes      yes         yes        yes
    thread_local    yes      yes      no          no
    constexpr       yes      no                   yes
    v}

    An `auto` beside another one has to stand for the type. It says nothing
    where the type is written, and C23 allows that only for an `auto` alone in a
    function:

    {v
    constexpr auto N = 2;        fine: N is an int
    constexpr auto int N = 2;    error: cannot combine `auto` with `constexpr`
    auto int n = 2;              fine in a function, as it was in C17
    v}

    `inline` and `_Noreturn` are not storage classes, and C23 lets them repeat.
*)

(** What is said of the specifiers of a declaration. Only for [Fit_together]
    does anyone look at what each of them asks of it, such as the value that a
    `constexpr` needs. Otherwise that would be a second error for one mistake.
*)
type t =
  | Fit_together  (** `static constexpr int M = 4;` *)
  | Wrong of Source.Diagnostic.t
      (** The error for the first that cannot be with one before it. It is not
          known what is meant, so outside of functions the name is unknown:

          {v
          static static int a = 1;       duplicate `static` specifier
          extern constexpr int N;        cannot combine `constexpr` with `extern`
          v} *)
  | Syntax_error
      (** `constexpr auto* P = nullptr;` or `static auto = 1;`. The type cannot
          be read or there is no name, which the parser reported. So it is not
          known whether the `auto` stands for the type. *)

val of_variables : Ast.var_decl -> t
(** [of_variables decl] is how the specifiers of [decl] go together. They can
    also be others than storage classes. *)

val of_function : Ast.fn_decl -> t
(** [of_function decl] is how the specifiers of [decl] go together, where a
    `constexpr` goes with any other. *)
