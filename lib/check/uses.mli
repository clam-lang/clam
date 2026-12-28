(** How variables are used, told from the syntax and the names alone, before
    anything has a type.

    {!Flow} needs two facts that come from code the check has not reached yet:

    {v
    void forget_it(int*?* place) {}

    int f(int*? p, int*? q) {
        forget_it(&p);           p is addressed, in all of the module
        if (q == nullptr) {
            return 0;
        }
        loop {
            auto x = *q;         q may be null here:
            q = p;               it is assigned to in the loop
        }
    }
    v} *)

val without_parens : Ast.expr -> Ast.expr
(** [without_parens e] is [e] without the parentheses around it: `x` for
    `((x))`. *)

val named : Resolve.t -> Ast.expr -> Symbol.t option
(** [named resolved e] is the symbol that [e] names, if it is a name alone, also
    in parentheses. It is [None] for `x.y`. *)

val addressed : Resolve.t -> Cst.Node.t -> Symbol.Set.t
(** [addressed resolved node] is every variable `x` with an `&x` anywhere under
    [node]. What it holds can change where no assignment to it is written.
    `&x.y` does not count. *)

val assigned : Resolve.t -> Cst.Node.t -> Symbol.Set.t
(** [assigned resolved node] is every variable `x` that is assigned to as a
    whole anywhere under [node], as by `x = 1;`. An assignment to `x.y` or
    `x[0]` does not count. *)
