(** What the body of a `constexpr` function must not do, wherever it is called:
    call a function that is not `constexpr`, and name a variable of a module.
    The body is checked against its mark once, where it is written, and not at
    each call that runs it at compile time ([DESIGN.md], "`constexpr`
    functions").

    {v
    int calls = 0;
    int plain(int n) { return n; }

    constexpr int next(int n) {
        calls++;                 error: `constexpr` functions cannot refer to
                                 the variables of a module
        return plain(n) + 1;     error: cannot call non-`constexpr` function
                                 `plain` in a `constexpr` function
    }
    v}

    A call through a pointer to a function is not looked at here. It runs at
    compile time if the function that it points to then is `constexpr`, as in
    C++. *)

(** Whether the function has a part that was reported, as a syntax error, the
    type of a parameter, or a member of a struct that it uses. Such a function
    is checked, to find more errors, but it cannot run.

    {v
    constexpr int twice(int n) {
        return n * ;             error: expected an expression, found `;`
    }
    v} *)
type body = Complete | Has_reported_part

type t = { errors : Source.Diagnostic.t list; body : body }

val check :
  value:(Symbol.t -> Interface.value option) ->
  has_reported_part:(Ty.t -> bool) ->
  Typed.fn ->
  t
(** [check ~value ~has_reported_part fn] is what is wrong with the body of [fn],
    a `constexpr` function, where [value] gives the declaration of a name
    outside of functions, and whether [fn] has a part that was reported.
    [has_reported_part ty] is whether something was reported about [ty] or the
    members of what it holds. A deferred statement, which is in the body once
    for each way out of its block, is reported once. *)

val has_invalid : Typed.expr -> bool
(** [has_invalid e] is whether [e] has a [Typed.Invalid] in it, so that
    something in it was reported, also in a part that is not evaluated. *)
