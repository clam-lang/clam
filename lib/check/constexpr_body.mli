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

(** Whether the function has a part that was reported, as a syntax error, or the
    type of a parameter. Such a function is checked, to find more errors, but it
    cannot run.

    {v
    constexpr int twice(int n) {
        return n * ;             error: expected an expression, found `;`
    }
    v} *)
type body = Complete | Has_reported_part

type t = { errors : Source.Diagnostic.t list; body : body }

val check : value:(Symbol.t -> Interface.value option) -> Typed.fn -> t
(** [check ~value fn] is what is wrong with the body of [fn], a `constexpr`
    function, where [value] gives the declaration of a name outside of
    functions, and whether [fn] has a part that was reported. A deferred
    statement, which is in the body once for each way out of its block, is
    reported once. *)
